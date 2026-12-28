//! Finding the projects that files belong to, compiling them, and keeping track of what each one
//! reported, so that diagnostics and queries never come from a compile that's out of date.

use std::cell::LazyCell;
use std::collections::{HashMap, HashSet};
use std::panic::{self, AssertUnwindSafe};
use std::path::{Path, PathBuf};
use std::sync::atomic::Ordering;

use indexmap::IndexMap;
use rue_compiler::{FileTree, normalize_path};
use rue_diagnostic::{Source, SourceKind};
use rue_options::{Project, find_project};
use tower_lsp_server::ls_types::FileChangeType;

use crate::cache::Cache;
use crate::paths;
use crate::worker::{Diagnostics, Snapshot, State};
use crate::{Task, diagnostic, invalid_manifest_diagnostics, manifest_diagnostics};

/// How many projects without any files open in the editor keep their last compile, which workspace
/// symbols are searched in. A compile takes a lot of memory, so the ones before those are
/// forgotten.
pub const CLOSED_PROJECTS: usize = 3;

/// A project that diagnostics were published for.
#[derive(Debug, Clone)]
pub struct Tracked {
    /// The path the project was found from, as the client reaches it, which is used to find it
    /// again.
    path: PathBuf,
    /// The files whose diagnostics were published.
    files: HashSet<SourceKind>,
    /// Directory symlinks relative to the entrypoint, which can be reached through different
    /// aliases between loads. A link is tracked even if no files remain under it.
    links: HashSet<PathBuf>,
}

/// The project that a file belongs to.
struct FoundProject {
    /// The canonical path of the project's manifest, or its entrypoint if it doesn't have one,
    /// which identifies it however the client reaches it.
    key: PathBuf,
    /// The project's manifest or entrypoint, as the client reaches it.
    path: PathBuf,
    /// The directory the project is in, as the client reaches it.
    root: PathBuf,
    /// The project, or why its manifest is invalid.
    project: Result<Project, toml::de::Error>,
}

impl FoundProject {
    fn find(path: &Path) -> Option<Self> {
        let (path, project) = match find_project(path, false) {
            Ok(Some(project)) => (
                project
                    .manifest_path
                    .clone()
                    .unwrap_or_else(|| project.entrypoint.clone()),
                Ok(project),
            ),
            Err(rue_options::Error::Toml { path, error }) => (path, Err(error)),
            Ok(None) | Err(_) => return None,
        };

        let root = if path.is_dir() {
            path.clone()
        } else {
            path.parent().unwrap_or(&path).to_path_buf()
        };

        // Only the directory is canonicalized, since a manifest can be a symlink that's shared
        // between projects
        let key = if path.is_dir() {
            paths::canonical(&path)?
        } else {
            paths::canonical(&root)?.join(path.file_name()?)
        };

        Some(Self {
            key,
            path,
            root,
            project,
        })
    }
}

/// The result of compiling a project, which hasn't been recorded yet.
struct Compiled {
    key: PathBuf,
    path: PathBuf,
    links: HashSet<PathBuf>,
    diagnostics: Diagnostics,
    /// The compile, which answers queries about the project's files.
    cache: Option<(Cache, Vec<Source>)>,
    /// Whether the project doesn't exist anymore, so it's no longer tracked.
    removed: bool,
    /// Whether the compile stopped partway, because the editor changed its files, so it has no
    /// results.
    cancelled: bool,
}

impl Compiled {
    fn removed(key: PathBuf) -> Self {
        Self {
            path: key.clone(),
            key,
            links: HashSet::new(),
            diagnostics: Diagnostics::new(),
            cache: None,
            removed: true,
            cancelled: false,
        }
    }
}

impl State {
    /// Recompiles the projects that the changed files belong to, if diagnostics were reported for
    /// them, and the projects of the files the editor changed. Projects that aren't the editor's
    /// are only compiled once the user opened one of their files, so that the server doesn't
    /// report diagnostics for the whole workspace.
    ///
    /// If it's `cancellable`, a project's compile stops partway once the editor changes its files,
    /// and it's compiled again once the edits stop.
    pub fn recompile(
        &mut self,
        changed: &[(PathBuf, FileChangeType)],
        edited: &[PathBuf],
        cancellable: bool,
    ) -> Diagnostics {
        let snapshot = self.shared.snapshot();

        let mut lookups = edited.to_vec();
        let mut removed = Vec::new();

        let watched = changed
            .iter()
            .filter_map(|(path, event)| {
                let canonical = paths::canonical(path)?;
                let kind = SourceKind::File(canonical.to_string_lossy().into_owned());
                Some((path, *event, canonical, kind))
            })
            .collect::<Vec<_>>();
        let mut entrypoints = Vec::new();

        // A project may not exist anymore, or may have become part of another one (for example,
        // if a manifest was deleted, or created in a parent directory). Its files are cleared, and
        // those open in the editor are compiled with whichever project they're part of now.
        for (key, tracked) in &self.published {
            if let Some(found) = FoundProject::find(&tracked.path)
                && &found.key == key
            {
                if !watched.is_empty()
                    && let Ok(project) = found.project
                {
                    // A watcher can report the target directly, with no ancestor inside
                    // the project. Resolve links once per batch in case they were retargeted.
                    let targets = tracked
                        .links
                        .iter()
                        .filter_map(|link| project.entrypoint.join(link).canonicalize().ok());
                    let roots = project
                        .entrypoint
                        .canonicalize()
                        .into_iter()
                        .chain(targets)
                        .collect::<Vec<_>>();
                    entrypoints.push((key, tracked, project.entrypoint, roots));
                }
                continue;
            }

            removed.push(key.clone());

            lookups.extend(
                tracked
                    .files
                    .iter()
                    .filter_map(|kind| self.shared.paths.open_path(kind)),
            );
        }

        // Each project is only compiled once, no matter how many of its files changed
        let mut projects = IndexMap::new();

        for path in lookups {
            if let Some(project) = FoundProject::find(&path) {
                projects.entry(project.key.clone()).or_insert(project);
            }
        }

        for (path, _) in changed {
            if let Some(project) = FoundProject::find(path)
                && self.published.contains_key(&project.key)
            {
                projects.entry(project.key.clone()).or_insert(project);
            }
        }

        // An earlier notification may have refreshed only one project. Rediscover every
        // enclosing project on creation or deletion, and when a project missed the file
        // (for example, because the previous load failed).
        let mut enclosing = HashSet::<&PathBuf>::new();
        for (client_path, event, path, kind) in &watched {
            if !client_path
                .file_name()
                .is_some_and(|name| name.to_string_lossy().ends_with(".rue"))
            {
                continue;
            }

            // An alias can lead into a subdirectory of the entrypoint before a
            // second link leads back out. Resolve the parents once per watched
            // path, only when the client and canonical paths aren't enough.
            let parents = LazyCell::new(|| {
                client_path
                    .ancestors()
                    .skip(1)
                    .filter_map(|parent| parent.canonicalize().ok())
                    .collect::<Vec<_>>()
            });
            let matches = entrypoints.iter().filter(|(_, _, entrypoint, roots)| {
                client_path.starts_with(entrypoint)
                    || roots.iter().any(|root| {
                        path.starts_with(root)
                            || (*client_path != path
                                && parents.iter().any(|parent| parent.starts_with(root)))
                    })
            });
            if *event != FileChangeType::CHANGED
                || matches
                    .clone()
                    .any(|(_, tracked, ..)| !tracked.files.contains(kind))
            {
                enclosing.extend(matches.map(|(key, ..)| *key));
            }
        }

        // A pending edit or another watched change can also schedule a project sharing
        // these files. Keep the relative order of all their previous publications.
        if !enclosing.is_empty() {
            for key in enclosing {
                if !projects.contains_key(key)
                    && let Some(project) = FoundProject::find(&self.published[key].path)
                    && &project.key == key
                {
                    projects.insert(key.clone(), project);
                }
            }
            projects.sort_by_key(|key, _| self.published.get_index_of(key));
        }

        let mut compiled = removed
            .into_iter()
            .map(Compiled::removed)
            .chain(
                projects
                    .values()
                    .map(|project| self.compile(project, &snapshot, cancellable)),
            )
            .collect::<Vec<_>>();

        // A nested project may exclude a changed file. If so, refresh the last project that
        // reported it, including when an edit is discarded on close or its compile was evicted.
        let mut providers = HashSet::new();
        let edits = edited.iter().filter_map(|path| {
            Some(SourceKind::File(
                paths::canonical(path)?.to_string_lossy().into_owned(),
            ))
        });
        for kind in edits.chain(watched.into_iter().map(|(.., kind)| kind)) {
            if !compiled
                .iter()
                .any(|project| project.diagnostics.contains_key(&kind))
                && let Some((key, _)) = self
                    .published
                    .iter()
                    .rev()
                    .find(|(_, tracked)| tracked.files.contains(&kind))
            {
                providers.insert(key);
            }
        }

        // If a project drops a file, refresh the others that reported it. Those compiles
        // can drop files too, including a deleted file found through a provider above.
        let initial = compiled.len();
        let mut start = 0;
        loop {
            let dropped = compiled[start..]
                .iter()
                .filter(|compiled| !compiled.cancelled)
                .flat_map(|compiled| {
                    self.published
                        .get(&compiled.key)
                        .into_iter()
                        .flat_map(|tracked| &tracked.files)
                        .filter(|kind| !compiled.diagnostics.contains_key(*kind))
                })
                .cloned()
                .collect::<HashSet<_>>();

            if providers.is_empty() && dropped.is_empty() {
                break;
            }

            start = compiled.len();
            for (key, tracked) in &self.published {
                if !projects.contains_key(key)
                    && (providers.contains(key) || !tracked.files.is_disjoint(&dropped))
                    && let Some(project) = FoundProject::find(&tracked.path)
                    && &project.key == key
                {
                    compiled.push(self.compile(&project, &snapshot, cancellable));
                    projects.insert(key.clone(), project);
                }
            }
            providers.clear();
        }

        // Record the additional projects in publication order, regardless of which one
        // dropped a file first, so the same project still answers for their shared files.
        compiled[initial..].sort_by_key(|project| self.published.get_index_of(&project.key));

        // Everything is compiled before any state is updated, so that a panic leaves the results
        // of the last compile in place
        let mut diagnostics = Diagnostics::new();

        for compiled in compiled {
            // The editor may have changed a project's files while it was compiling, in which case
            // its diagnostics are already out of date, so they aren't published, and the project
            // is compiled again with the edits. Queries still use it, since it's newer than the
            // last compile that was published. A compile that stopped partway has no results.
            if compiled.cancelled || self.shared.is_stale(&snapshot, compiled.diagnostics.keys()) {
                if let Some((cache, files)) = compiled.cache {
                    self.insert_project(compiled.key, cache, files, &snapshot);
                }

                self.compile_later(compiled.path);
                continue;
            }

            diagnostics.extend(self.update_project(compiled, &snapshot));
        }

        self.forget_closed_projects();
        self.forget_compilers(projects.values());

        diagnostics
    }

    /// Compiles a project, without updating any state. If it's `cancellable`, it stops partway
    /// once the editor changes the project's files.
    fn compile(&self, found: &FoundProject, snapshot: &Snapshot, cancellable: bool) -> Compiled {
        #[cfg(test)]
        self.shared.compiles.fetch_add(1, Ordering::Relaxed);

        // The project's files are reported with the paths the client uses for them, including
        // its manifest, which can be a symlink
        self.shared.paths.add_root(&found.root);

        if found.path.is_symlink() {
            self.shared.paths.add_alias(&found.path);
        }

        let project = match &found.project {
            Ok(project) => project,
            Err(error) => {
                return Compiled {
                    key: found.key.clone(),
                    path: found.path.clone(),
                    links: HashSet::new(),
                    diagnostics: invalid_manifest_diagnostics(&found.path, error),
                    cache: None,
                    removed: false,
                    cancelled: false,
                };
            }
        };

        let mut diagnostics = Diagnostics::new();
        let mut cache = None;

        let mut ctx = self.compiler(project.options);
        let mut sources = snapshot.sources.clone();

        self.shared.inject_panic(Task::Compile);
        self.shared.wait_at_gate();

        let mut links = HashSet::new();
        let tree = FileTree::load_path_with_directory_links(
            &mut ctx,
            &project.entrypoint,
            &mut sources,
            |path| {
                if let Ok(link) = path.strip_prefix(&project.entrypoint)
                    && !link.as_os_str().is_empty()
                {
                    links.insert(link.to_path_buf());
                }
            },
        );

        // If the project can't be compiled (for example, because its entrypoint was deleted), only
        // the manifest's diagnostics are reported, and those of its files are cleared
        if let Ok(tree) = tree {
            if cancellable {
                let files = tree
                    .all_files()
                    .into_iter()
                    .map(|file| file.source.kind.clone())
                    .collect();

                ctx.set_cancel(Some(self.shared.cancel(snapshot, files)));
            }

            tree.compile(&mut ctx);

            // The compiler is kept to answer queries, which don't stop
            ctx.set_cancel(None);

            if ctx.is_cancelled() {
                #[cfg(test)]
                self.shared.cancelled.fetch_add(1, Ordering::Relaxed);

                return Compiled {
                    key: found.key.clone(),
                    path: found.path.clone(),
                    links,
                    diagnostics: Diagnostics::new(),
                    cache: None,
                    removed: false,
                    cancelled: true,
                };
            }

            let related_information = self.shared.related_information.load(Ordering::Relaxed);

            let mut hashes = HashMap::new();

            for item in ctx.take_diagnostics() {
                diagnostics
                    .entry(item.srcloc.source.kind.clone())
                    .or_default()
                    .push(diagnostic(
                        &item,
                        related_information,
                        &self.shared.paths,
                        &mut hashes,
                    ));
            }

            let files = tree
                .all_files()
                .into_iter()
                .filter(|file| matches!(file.source.kind, SourceKind::File(_)))
                .map(|file| file.source.clone())
                .collect::<Vec<_>>();

            for source in &files {
                diagnostics.entry(source.kind.clone()).or_default();
            }

            if let Some(source) = files.first().cloned() {
                cache = Some((Cache::new(ctx, tree, source, &project.entrypoint), files));
            }
        } else if let Some(previous) = self.published.get(&found.key) {
            // A failed load can stop before reaching other links. Keep only those
            // still present under this entrypoint until a complete walk replaces them.
            links.extend(
                previous
                    .links
                    .iter()
                    .filter(|link| project.entrypoint.join(link).is_symlink())
                    .cloned(),
            );
        }

        // Always include the manifest, so that its diagnostics are cleared once they're fixed
        if let Some(path) = &project.manifest_path
            && let Ok(kind) = normalize_path(path)
        {
            diagnostics.insert(kind, manifest_diagnostics(path, project));
        }

        Compiled {
            key: found.key.clone(),
            path: found.path.clone(),
            links,
            diagnostics,
            cache,
            removed: false,
            cancelled: false,
        }
    }

    /// Records the result of compiling a project, and returns the diagnostics to publish. The
    /// files it published diagnostics for last time but not this time get theirs cleared, and
    /// their caches are removed, since they're not part of the project anymore (unless another
    /// project includes them).
    fn update_project(&mut self, compiled: Compiled, snapshot: &Snapshot) -> Diagnostics {
        let Compiled {
            key,
            path,
            mut diagnostics,
            links,
            cache,
            removed,
            cancelled: _,
        } = compiled;

        // Keep publication order even after a project's compile is forgotten.
        let previous = self.published.shift_remove(&key);
        if !removed {
            let files = diagnostics.keys().cloned().collect();
            self.published
                .insert(key.clone(), Tracked { path, files, links });
        }

        let removed = previous
            .map(|tracked| tracked.files)
            .unwrap_or_default()
            .into_iter()
            .filter(|kind| {
                !diagnostics.contains_key(kind)
                    && !self
                        .published
                        .values()
                        .any(|tracked| tracked.files.contains(kind))
            })
            .collect::<Vec<_>>();

        for kind in removed {
            self.remove_file(&kind);
            diagnostics.insert(kind, Vec::new());
        }

        // A project that couldn't be compiled can't answer queries
        match cache {
            Some((cache, files)) => self.insert_project(key, cache, files, snapshot),
            None => self.remove_project(&key),
        }

        diagnostics
    }

    /// Forgets the compiles of projects that don't answer queries for one with a file open in the
    /// editor, except for the last [`CLOSED_PROJECTS`]. Their diagnostics stay, and they're compiled
    /// again if one of their files is opened or changes on disk.
    fn forget_closed_projects(&mut self) {
        if self.projects.len() <= CLOSED_PROJECTS {
            return;
        }

        let documents = self.shared.paths.open_documents();
        let open = documents
            .iter()
            .filter_map(|(_, path)| Some(FoundProject::find(path)?.key))
            .collect::<HashSet<_>>();

        // A file that several projects include is answered for by the last one that compiled it,
        // which isn't always one that's open
        let needed = open
            .iter()
            .filter_map(|key| self.published.get(key))
            .flat_map(|tracked| &tracked.files)
            // An open file may be outside its nearest project's entrypoint, yet included by
            // another project whose compile still answers queries about it.
            .chain(documents.iter().map(|(kind, _)| kind))
            .filter_map(|kind| Some(&self.files.get(kind)?.0))
            .chain(&open)
            .collect::<HashSet<_>>();

        let forgotten = self
            .projects
            .keys()
            .rev()
            .filter(|key| !needed.contains(key))
            .skip(CLOSED_PROJECTS)
            .cloned()
            .collect::<Vec<_>>();

        for key in forgotten {
            self.remove_project(&key);
        }
    }

    /// Forgets the compilers for options that none of the projects that are kept were compiled
    /// with, such as those from before a manifest changed. Those of the projects compiled just now
    /// are kept even if they have no compile, since they're likely to be compiled again.
    fn forget_compilers<'a>(&mut self, recent: impl Iterator<Item = &'a FoundProject>) {
        let recent = recent
            .filter_map(|found| Some(found.project.as_ref().ok()?.options))
            .collect::<HashSet<_>>();

        let used = self
            .projects
            .values()
            .map(Cache::options)
            .collect::<HashSet<_>>();

        self.compilers.get_mut().retain(|options, compiler| {
            recent.contains(options) || used.contains(compiler.options())
        });
    }

    /// Compiles a project again, without reporting anything, after a query panicked partway
    /// through changing its compile's state.
    pub fn rebuild(&mut self, key: &PathBuf) {
        let snapshot = self.shared.snapshot();

        let compiled = self.published.get(key).and_then(|tracked| {
            let project = FoundProject::find(&tracked.path)?;
            panic::catch_unwind(AssertUnwindSafe(|| {
                self.compile(&project, &snapshot, false)
            }))
            .ok()
        });

        match compiled.and_then(|compiled| Some((compiled.key, compiled.cache?))) {
            Some((key, (cache, files))) => self.insert_project(key, cache, files, &snapshot),
            None => self.remove_project(key),
        }
    }
}
