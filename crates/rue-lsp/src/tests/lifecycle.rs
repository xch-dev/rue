//! Tests for how the server keeps its state and the editor's diagnostics up to date as documents
//! are opened and closed, and as files change on disk.

use std::time::Duration;

use serde_json::{Value, json};
use tower_lsp_server::ls_types::{FileChangeType, Uri};

use super::MANIFEST;
use super::protocol::{Client, MISMATCH, SOURCE, TempProject};
use crate::Task;
use crate::paths::path_to_uri;
use crate::project::CLOSED_PROJECTS;

const CREATED: FileChangeType = FileChangeType::CREATED;
const CHANGED: FileChangeType = FileChangeType::CHANGED;
const DELETED: FileChangeType = FileChangeType::DELETED;

/// Long enough for a compile that's being held to have started.
const TIMEOUT: Duration = Duration::from_secs(30);

/// Declares `other`, which is unused (a warning) and has a type error.
const OTHER: &str = "fn other() -> Int {\n    \"hello\"\n}\n";

#[tokio::test]
async fn test_close_reverts_to_disk() {
    let project = TempProject::new(&[("main.rue", SOURCE)]);
    let main = project.uri("main.rue");

    let mut client = Client::initialized().await;

    client.open(&main, MISMATCH).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: []", "main.rue: [1]"]
    );

    // The unsaved type error is discarded, and the warning in the file on disk is reported
    client.close(&main).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: []", "main.rue: [2]"]
    );
}

#[tokio::test]
async fn test_close_after_delete_discards_text() {
    let project = TempProject::new(&[("main.rue", SOURCE), ("other.rue", OTHER)]);
    let other = project.uri("other.rue");

    let mut client = Client::initialized().await;

    // The unsaved text fixes the type error
    client
        .open(&other, "fn other() -> Int {\n    42\n}\n")
        .await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: []", "main.rue: [2]", "other.rue: [2]"]
    );

    // Switching branches deletes the file, and then the editor closes it
    project.remove("other.rue");
    client.watched(&[(&other, DELETED)]).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: []", "main.rue: [2]", "other.rue: []"]
    );

    client.close(&other).await;
    client.sync().await;

    // Once the file is back, what's on disk is compiled, not the text the editor had
    project.write("other.rue", OTHER);
    client.watched(&[(&other, CREATED)]).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: []", "main.rue: [2]", "other.rue: [2, 1]"]
    );
}

#[tokio::test]
async fn test_deleted_file_is_cleared() {
    let project = TempProject::new(&[("main.rue", SOURCE), ("other.rue", OTHER)]);
    let main = project.uri("main.rue");
    let other = project.uri("other.rue");

    let mut client = Client::initialized().await;

    client.open(&main, SOURCE).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: []", "main.rue: [2]", "other.rue: [2, 1]"]
    );
    assert_ne!(client.hover(&other, 0, 4).await, Value::Null);

    // The file isn't part of the project anymore, so its diagnostics are cleared, and it can't be
    // queried
    project.remove("other.rue");
    client.watched(&[(&other, DELETED)]).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: []", "main.rue: [2]", "other.rue: []"]
    );
    assert_eq!(client.hover(&other, 0, 4).await, Value::Null);
    assert_ne!(client.hover(&main, 2, 6).await, Value::Null);
}

#[tokio::test]
async fn test_uncompilable_project_is_cleared() {
    let project = TempProject::with_manifest(
        Some("[compiler]\nentrypoint = \"main.rue\"\nstd = false\n"),
        &[("main.rue", MISMATCH)],
    );
    let main = project.uri("main.rue");

    let mut client = Client::initialized().await;

    client.open(&main, MISMATCH).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: []", "main.rue: [1]"]
    );

    // Without its entrypoint, the project can't be compiled at all
    project.remove("main.rue");
    client.watched(&[(&main, DELETED)]).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: []", "main.rue: []"]
    );
    assert_eq!(client.hover(&main, 0, 4).await, Value::Null);

    // Once it's back, so are the diagnostics
    project.write("main.rue", MISMATCH);
    client.watched(&[(&main, CREATED)]).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: []", "main.rue: [1]"]
    );
    assert_ne!(client.hover(&main, 0, 4).await, Value::Null);
}

/// The manifest is read from disk, so it applies once it's saved, even if the editor doesn't
/// report changes to files on disk.
#[tokio::test]
async fn test_saving_manifest_applies_it() {
    let project = TempProject::new(&[("main.rue", SOURCE)]);
    let main = project.uri("main.rue");
    let manifest = project.uri("Rue.toml");

    let mut client = Client::initialized().await;
    client.open(&main, SOURCE).await;
    client.open(&manifest, MANIFEST).await;
    client.sync().await;

    project.write("Rue.toml", "[compiler\n");
    client.save(&manifest).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: [1]", "main.rue: []"]
    );
}

#[tokio::test]
async fn test_invalid_manifest_clears_project() {
    let project = TempProject::new(&[("main.rue", SOURCE), ("other.rue", OTHER)]);
    let main = project.uri("main.rue");
    let other = project.uri("other.rue");
    let manifest = project.uri("Rue.toml");

    let mut client = Client::initialized().await;

    client.open(&main, SOURCE).await;
    client.sync().await;

    project.write("Rue.toml", "[compiler\n");
    client.watched(&[(&manifest, CHANGED)]).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: [1]", "main.rue: []", "other.rue: []"]
    );
    assert_eq!(client.hover(&other, 0, 4).await, Value::Null);

    project.write("Rue.toml", MANIFEST);
    client.watched(&[(&manifest, CHANGED)]).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: []", "main.rue: [2]", "other.rue: [2, 1]"]
    );
    assert_ne!(client.hover(&other, 0, 4).await, Value::Null);
}

#[tokio::test]
async fn test_watched_files_recompile() {
    let project = TempProject::new(&[("main.rue", SOURCE)]);
    let main = project.uri("main.rue");
    let other = project.uri("other.rue");
    let manifest = project.uri("Rue.toml");

    let mut client = Client::initialized().await;

    client.open(&main, SOURCE).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: []", "main.rue: [2]"]
    );

    // A file created outside of the editor is compiled, and the project is only compiled once for
    // all of the changes
    let compiles = client.compiles();
    project.write("other.rue", OTHER);
    client.watched(&[(&other, CREATED), (&main, CHANGED)]).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: []", "main.rue: [2]", "other.rue: [2, 1]"]
    );
    assert_eq!(client.compiles(), compiles + 1);

    // So is a change to the manifest
    project.write(
        "Rue.toml",
        format!("{MANIFEST}\n[lints]\nunnecessary_plus = \"allow\"\n"),
    );
    client.watched(&[(&manifest, CHANGED)]).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: []", "main.rue: []", "other.rue: [2, 1]"]
    );

    // Files that aren't part of a project are ignored
    let compiles = client.compiles();
    let outside = path_to_uri(&std::env::temp_dir().join("rue-lsp-nonexistent/main.rue")).unwrap();
    let untitled = "untitled:Untitled-1".parse::<Uri>().unwrap();
    client
        .watched(&[(&outside, CHANGED), (&untitled, CHANGED)])
        .await;
    client.assert_no_messages().await;
    assert_eq!(client.compiles(), compiles);
}

#[tokio::test]
async fn test_deleted_manifest_leaves_project() {
    // Without the manifest, `lib.rue` is compiled on its own, since there's no `main.rue`
    let project = TempProject::new(&[("lib.rue", OTHER)]);
    let lib = project.uri("lib.rue");
    let manifest = project.uri("Rue.toml");

    let mut client = Client::initialized().await;

    client.open(&lib, OTHER).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: []", "lib.rue: [2, 1]"]
    );

    project.remove("Rue.toml");
    client.watched(&[(&manifest, DELETED)]).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: []", "lib.rue: [2, 1]"]
    );
    assert_ne!(client.hover(&lib, 0, 4).await, Value::Null);
}

#[tokio::test]
async fn test_deleted_manifest_in_any_order() {
    for manifest_first in [false, true] {
        let project = TempProject::new(&[("main.rue", SOURCE)]);
        let main = project.uri("main.rue");
        let manifest = project.uri("Rue.toml");

        let mut client = Client::initialized().await;

        client.open(&main, SOURCE).await;
        client.sync().await;

        // Without the manifest, the directory is a project because it has a `main.rue`
        project.remove("Rue.toml");

        let mut changes = [(&main, CHANGED), (&manifest, DELETED)];

        if manifest_first {
            changes.reverse();
        }

        client.watched(&changes).await;
        assert_eq!(
            project.published(&client.sync().await),
            ["Rue.toml: []", "main.rue: [2]"]
        );
        assert_ne!(client.hover(&main, 2, 6).await, Value::Null);
    }
}

#[tokio::test]
async fn test_deleted_entrypoint_without_manifest() {
    let project = TempProject::with_manifest(
        None,
        &[
            ("main.rue", SOURCE),
            ("other.rue", OTHER),
            ("third.rue", "fn third() -> Int {\n    1\n}\n"),
        ],
    );
    let main = project.uri("main.rue");
    let other = project.uri("other.rue");

    let mut client = Client::initialized().await;

    client.open(&other, OTHER).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["main.rue: [2]", "other.rue: [2, 1]", "third.rue: [2]"]
    );

    // Without `main.rue`, the directory isn't a project anymore, so `other.rue` is compiled on its
    // own since it's open, and `third.rue` is cleared since it isn't
    project.remove("main.rue");
    client.watched(&[(&main, DELETED)]).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["main.rue: []", "other.rue: [2, 1]", "third.rue: []"]
    );
    assert_eq!(client.hover(&main, 2, 6).await, Value::Null);
}

#[tokio::test]
async fn test_watched_files_panic_keeps_state() {
    let project = TempProject::new(&[("main.rue", SOURCE), ("other.rue", OTHER)]);
    let main = project.uri("main.rue");
    let other = project.uri("other.rue");

    let mut client = Client::initialized().await;

    client.open(&main, SOURCE).await;
    client.sync().await;

    project.remove("other.rue");

    client.inject_panic(Some(Task::Compile));
    client.watched(&[(&other, DELETED)]).await;
    assert_eq!(
        client.panic_message().await,
        "Internal error while compiling: injected panic"
    );

    // Nothing was recorded, so the file is still cleared once compiling works again
    client.inject_panic(None);
    client.watched(&[(&other, DELETED)]).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: []", "main.rue: [2]", "other.rue: []"]
    );
}

#[tokio::test]
async fn test_manifest_created_in_parent_takes_over() {
    let project = TempProject::with_manifest(
        None,
        &[
            ("b/main.rue", SOURCE),
            ("b/other.rue", OTHER),
            ("src/main.rue", MISMATCH),
        ],
    );
    let other = project.uri("b/other.rue");
    let manifest = project.uri("Rue.toml");

    let mut client = Client::initialized().await;

    client.open(&other, OTHER).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["b/main.rue: [2]", "b/other.rue: [2, 1]"]
    );

    // The new manifest's project only includes `src`, so `b` isn't part of any project anymore
    project.write(
        "Rue.toml",
        "[compiler]\nentrypoint = \"src\"\nstd = false\n",
    );
    client.watched(&[(&manifest, CREATED)]).await;
    assert_eq!(
        project.published(&client.sync().await),
        [
            "Rue.toml: []",
            "b/main.rue: []",
            "b/other.rue: []",
            "src/main.rue: [1]"
        ]
    );
    assert_eq!(client.hover(&other, 0, 4).await, Value::Null);
}

#[tokio::test]
async fn test_unopened_projects_are_ignored() {
    let project = TempProject::new(&[("main.rue", SOURCE)]);
    let standalone = TempProject::with_manifest(None, &[("lone.rue", OTHER)]);

    let mut client = Client::initialized().await;

    // Neither project has an open file, so neither is compiled
    standalone.write("new.rue", OTHER);
    client
        .watched(&[
            (&project.uri("main.rue"), CHANGED),
            (&standalone.uri("lone.rue"), CHANGED),
            (&standalone.uri("new.rue"), CREATED),
        ])
        .await;
    client.assert_no_messages().await;
    assert_eq!(client.compiles(), 0);
}

#[tokio::test]
async fn test_close_deleted_standalone_file() {
    // Without watchers, the server only finds out that the file was deleted when it's closed
    let project = TempProject::with_manifest(None, &[("lone.rue", OTHER)]);
    let lone = project.uri("lone.rue");

    let mut client = Client::initialized().await;

    client.open(&lone, OTHER).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["lone.rue: [2, 1]"]
    );

    project.remove("lone.rue");
    client.close(&lone).await;
    assert_eq!(project.published(&client.sync().await), ["lone.rue: []"]);
}

#[tokio::test]
async fn test_panic_keeps_removed_project() {
    let project = TempProject::new(&[("lib.rue", OTHER)]);
    let lib = project.uri("lib.rue");
    let manifest = project.uri("Rue.toml");

    let mut client = Client::initialized().await;

    client.open(&lib, OTHER).await;
    client.sync().await;

    project.remove("Rue.toml");

    client.inject_panic(Some(Task::Compile));
    client.watched(&[(&manifest, DELETED)]).await;
    assert_eq!(
        client.panic_message().await,
        "Internal error while compiling: injected panic"
    );

    // The project wasn't removed, so it still answers queries, and it's removed once compiling
    // works again
    assert_ne!(client.hover(&lib, 0, 4).await, Value::Null);

    client.inject_panic(None);
    client.watched(&[(&manifest, DELETED)]).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: []", "lib.rue: [2, 1]"]
    );
}

#[tokio::test]
async fn test_nested_project_keeps_shared_files() {
    // The inner project allows unused functions, so its diagnostics differ from the outer one's
    let project = TempProject::new(&[
        ("main.rue", SOURCE),
        (
            "sub/Rue.toml",
            &format!("{MANIFEST}\n[lints]\nunused_function = \"allow\"\n"),
        ),
        ("sub/x.rue", OTHER),
    ]);
    let main = project.uri("main.rue");
    let x = project.uri("sub/x.rue");

    let mut client = Client::initialized().await;

    // Both projects include `sub/x.rue`, since the outer one compiles every directory, and the
    // outer one was compiled last
    client.open(&x, OTHER).await;
    client.open(&main, SOURCE).await;
    let published = project.published(&client.sync().await);
    assert!(
        published.contains(&"sub/x.rue: [2, 1]".to_string()),
        "{published:?}"
    );

    // The outer project can't be compiled anymore, so the inner one reports the file again
    project.write("Rue.toml", "[compiler\n");
    client.close(&main).await;
    assert_eq!(
        project.published(&client.sync().await),
        [
            "Rue.toml: [1]",
            "main.rue: []",
            "sub/Rue.toml: []",
            "sub/x.rue: [1]"
        ]
    );
    assert_ne!(client.hover(&x, 0, 4).await, Value::Null);
}

#[tokio::test]
async fn test_close_after_directory_deleted() {
    let project = TempProject::new(&[("main.rue", SOURCE), ("sub/x.rue", OTHER)]);
    let x = project.uri("sub/x.rue");

    let mut client = Client::initialized().await;

    // The unsaved text fixes the type error
    client.open(&x, "fn other() -> Int {\n    42\n}\n").await;
    client.sync().await;

    project.remove("sub");
    client.watched(&[(&x, DELETED)]).await;
    client.close(&x).await;
    client.sync().await;

    // Once the file is back, what's on disk is compiled, not the text the editor had
    project.write("sub/x.rue", OTHER);
    client.watched(&[(&x, CREATED)]).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: []", "main.rue: [2]", "sub/x.rue: [2, 1]"]
    );
}

#[tokio::test]
async fn test_failed_compile_stays_tracked() {
    let project = TempProject::with_manifest(None, &[("main.rue", SOURCE)]);
    let main = project.uri("main.rue");
    let bad = project.uri("bad.rue");

    let mut client = Client::initialized().await;

    client.open(&main, SOURCE).await;
    client.sync().await;

    // A file that isn't valid UTF-8 can't be read, so the project can't be compiled
    project.write("bad.rue", [0xff, 0xfe]);
    client.watched(&[(&bad, CREATED)]).await;
    assert_eq!(project.published(&client.sync().await), ["main.rue: []"]);

    project.remove("bad.rue");
    client.watched(&[(&bad, DELETED)]).await;
    assert_eq!(project.published(&client.sync().await), ["main.rue: [2]"]);
}

#[tokio::test]
async fn test_watched_change_keeps_unsaved_text() {
    let project = TempProject::new(&[("main.rue", SOURCE)]);
    let main = project.uri("main.rue");

    let mut client = Client::initialized().await;

    client.open(&main, MISMATCH).await;
    client.sync().await;

    // The file changed on disk, but the editor's text is still what's compiled
    project.write("main.rue", "fn main() -> Int {\n    42\n}\n");
    client.watched(&[(&main, CHANGED)]).await;
    assert_eq!(
        project.published(&client.sync().await),
        ["Rue.toml: []", "main.rue: [1]"]
    );
}

#[tokio::test]
async fn test_registers_file_watchers() {
    let mut client = Client::new();

    let messages = client
        .initialize_with(json!({
            "capabilities": {
                "workspace": { "didChangeWatchedFiles": { "dynamicRegistration": true } },
            },
        }))
        .await;

    assert_eq!(messages.len(), 1, "{messages:?}");
    assert_eq!(messages[0].method(), "client/registerCapability");
    assert_eq!(
        messages[0].params().unwrap()["registrations"],
        json!([{
            "id": "rue-watched-files",
            "method": "workspace/didChangeWatchedFiles",
            "registerOptions": {
                "watchers": [
                    { "globPattern": "**/*.rue" },
                    { "globPattern": "**/Rue.toml" },
                ],
            },
        }])
    );
}

#[tokio::test]
async fn test_closed_projects_are_forgotten() {
    assert_eq!(CLOSED_PROJECTS, 3, "the test has to change with it");

    let project = TempProject::with_manifest(None, &[]);
    let names = (0..7).map(|i| format!("p{i}")).collect::<Vec<_>>();
    let mut uris = Vec::new();
    let text = |name: &str| format!("fn {name}() -> Int {{\n    42\n}}\n");

    for name in &names {
        project.write(&format!("{name}/Rue.toml"), MANIFEST);
        project.write(&format!("{name}/main.rue"), text(name));
        uris.push(project.uri(&format!("{name}/main.rue")));
    }

    let compiled = async |client: &Client| {
        let projects = client.projects().await;
        projects
            .iter()
            .map(|key| key.parent().unwrap().file_name().unwrap())
            .map(|name| name.to_string_lossy().into_owned())
            .collect::<Vec<_>>()
    };

    // The first two stay open, and the others are closed again
    let mut client = Client::initialized().await;
    for (i, (name, uri)) in names.iter().zip(&uris).take(6).enumerate() {
        client.open(uri, &text(name)).await;

        if i > 1 {
            client.close(uri).await;
        }
    }

    // The unused functions are still reported in every project
    let published = project.published(&client.sync().await);
    for name in &names[..6] {
        assert!(
            published.contains(&format!("{name}/main.rue: [2]"))
                && !published.contains(&format!("{name}/main.rue: []")),
            "{published:?}"
        );
    }

    // The open projects are kept however long ago they were compiled, along with the last few of
    // the others, and they're the ones that still answer queries
    assert_eq!(compiled(&client).await, ["p0", "p1", "p3", "p4", "p5"]);

    let mut answered = Vec::new();
    for (name, uri) in names.iter().zip(&uris).take(6) {
        if client.hover(uri, 0, 4).await != Value::Null {
            answered.push(name.as_str());
        }
    }
    assert_eq!(answered, ["p0", "p1", "p3", "p4", "p5"]);

    let response = client
        .request("workspace/symbol", Some(json!({ "query": "p" })))
        .await;
    let symbols = response
        .result()
        .unwrap()
        .as_array()
        .unwrap()
        .iter()
        .map(|symbol| symbol["name"].as_str().unwrap())
        .collect::<Vec<_>>();
    assert_eq!(symbols, ["p0", "p1", "p3", "p4", "p5"]);

    // Closing a file compiles its project again, so it's now the last of the closed ones
    client.close(&uris[1]).await;
    client.sync().await;
    assert_eq!(compiled(&client).await, ["p0", "p4", "p5", "p1"]);

    // One that's open doesn't take the place of a closed one
    client.open(&uris[6], &text("p6")).await;
    client.sync().await;
    assert_eq!(compiled(&client).await, ["p0", "p4", "p5", "p1", "p6"]);

    // A project that was forgotten is compiled again once it's opened, or its files change
    client.open(&uris[3], &text("p3")).await;
    assert_ne!(client.hover(&uris[3], 0, 4).await, Value::Null);

    project.write("p2/main.rue", "fn changed() -> Int {\n    \"hello\"\n}\n");
    client.sync().await;
    client.watched(&[(&uris[2], CHANGED)]).await;
    let published = project.published(&client.sync().await);
    assert!(
        published.contains(&"p2/main.rue: [2, 1]".to_string()),
        "{published:?}"
    );
}

#[tokio::test]
async fn test_projects_that_open_documents_need_are_not_forgotten() {
    // The outer project includes the files of the inner one, and `aside` only compiles `src`
    let project = TempProject::with_manifest(
        None,
        &[
            ("outer/Rue.toml", MANIFEST),
            ("outer/main.rue", SOURCE),
            ("outer/inner/Rue.toml", MANIFEST),
            ("outer/inner/x.rue", OTHER),
            ("aside/Rue.toml", "[compiler]\nentrypoint = \"src\"\n"),
            ("aside/src/main.rue", SOURCE),
            ("aside/scratch.rue", OTHER),
        ],
    );
    let outer = project.uri("outer/main.rue");
    let inner = project.uri("outer/inner/x.rue");
    let compiled = project.uri("aside/src/main.rue");
    let scratch = project.uri("aside/scratch.rue");

    let mut client = Client::initialized().await;
    client.open(&outer, SOURCE).await;
    client.open(&scratch, OTHER).await;

    // The inner project is compiled last, so it answers for its file
    client.open(&inner, OTHER).await;
    client.close(&inner).await;

    fill_closed_projects(&mut client, &project, CLOSED_PROJECTS + 1).await;
    assert_eq!(client.projects().await.len(), CLOSED_PROJECTS + 3);

    for uri in [&outer, &inner, &compiled] {
        assert_ne!(client.hover(uri, 0, 4).await, Value::Null, "{uri:?}");
    }
}

async fn fill_closed_projects(client: &mut Client, project: &TempProject, count: usize) {
    for i in 0..count {
        project.write(&format!("p{i}/Rue.toml"), MANIFEST);
        project.write(&format!("p{i}/main.rue"), SOURCE);

        let uri = project.uri(&format!("p{i}/main.rue"));
        client.open(&uri, SOURCE).await;
        client.close(&uri).await;
    }

    client.sync().await;
}

// The nearest manifest excludes scratch.rue, but the outer project compiles it.
fn nested_project(root: Option<&str>) -> TempProject {
    TempProject::with_manifest(
        root,
        &[
            ("main.rue", SOURCE),
            ("outer/Rue.toml", MANIFEST),
            ("outer/main.rue", SOURCE),
            (
                "outer/inner/Rue.toml",
                "[compiler]\nentrypoint = \"src\"\nstd = false\n",
            ),
            ("outer/inner/src/main.rue", SOURCE),
            ("outer/inner/scratch.rue", OTHER),
        ],
    )
}

#[tokio::test]
async fn test_recreated_file_compiled_only_by_an_outer_project() {
    // Try both a single provider and two with different lint settings.
    let root =
        format!("{MANIFEST}\n[lints]\nunnecessary_plus = \"allow\"\nunused_function = \"allow\"\n");
    for manifest in [None, Some(root.as_str())] {
        let project = nested_project(manifest);
        let path = "outer/inner/scratch.rue";
        let scratch = project.uri(path);
        let mut client = Client::initialized().await;
        if manifest.is_some() {
            client.open(&project.uri("main.rue"), SOURCE).await;
            client.sync().await;
        }
        client.open(&project.uri("outer/main.rue"), SOURCE).await;
        client.sync().await;
        client.open(&scratch, OTHER).await;
        client.sync().await;
        let hover = client.hover(&scratch, 0, 4).await;
        assert_ne!(hover, Value::Null);
        client.close(&scratch).await;
        client.sync().await;

        project.remove(path);
        client.watched(&[(&scratch, DELETED)]).await;
        let deleted = project.published(&client.sync().await);
        assert!(deleted.contains(&format!("{path}: []")), "{deleted:?}");
        assert_eq!(client.hover(&scratch, 0, 4).await, Value::Null);
        // The last publisher still wins for files the projects share.
        assert!(
            deleted.contains(&"outer/main.rue: [2]".to_string()),
            "{deleted:?}"
        );

        project.write(path, OTHER);
        client.watched(&[(&scratch, CREATED)]).await;
        let created = project.published(&client.sync().await);
        assert!(created.contains(&format!("{path}: [2, 1]")), "{created:?}");
        assert_eq!(client.hover(&scratch, 0, 4).await, hover);
    }
}

#[tokio::test]
async fn test_recreated_file_refreshes_root_callers() {
    let root = format!("{MANIFEST}\n[lints]\nunnecessary_plus = \"allow\"\n");
    let project = nested_project(Some(&root));
    let path = "outer/inner/scratch.rue";
    let scratch = project.uri(path);
    let source = "export fn value() -> Int { 42 }";
    project.write(path, source);
    let caller = "fn main() -> Int { outer::inner::scratch::value() }";
    let outer = project.uri("outer/main.rue");
    let main = project.uri("main.rue");
    for (root_last, batched) in [(false, false), (true, false), (false, true), (true, true)] {
        let mut client = Client::initialized().await;
        let mut files = [(&main, caller), (&outer, SOURCE)];
        if root_last {
            files.reverse();
        }
        for (uri, text) in files {
            client.open(uri, text).await;
            client.sync().await;
        }

        // Another event in the same batch can schedule the outer project first.
        let manifest = project.uri("outer/Rue.toml");
        let changes = |event| {
            let mut changes = vec![(&scratch, event)];
            if batched {
                changes.push((&manifest, CHANGED));
            }
            changes
        };
        let expected = if root_last {
            "outer/main.rue: []"
        } else {
            "outer/main.rue: [2]"
        };

        project.remove(path);
        client.watched(&changes(DELETED)).await;
        let deleted = project.published(&client.sync().await);
        assert!(
            deleted.contains(&"main.rue: [1]".to_string()),
            "{deleted:?}"
        );

        project.write(path, source);
        client.watched(&changes(CREATED)).await;
        let created = project.published(&client.sync().await);
        assert!(created.contains(&"main.rue: []".to_string()), "{created:?}");
        assert!(deleted.contains(&expected.to_string()), "{deleted:?}");
        assert!(created.contains(&expected.to_string()), "{created:?}");
        assert!(
            created.contains(&"outer/Rue.toml: []".to_string()),
            "{created:?}"
        );
    }
}

#[tokio::test]
async fn test_recreation_after_a_manifest_notification() {
    let project = nested_project(Some(MANIFEST));
    let path = "outer/inner/scratch.rue";
    let scratch = project.uri(path);
    let source = "export fn value() -> Int { 42 }";
    project.write(path, source);
    let mut client = Client::initialized().await;
    client
        .open(
            &project.uri("main.rue"),
            "fn main() -> Int { outer::inner::scratch::value() }",
        )
        .await;
    client.sync().await;
    client.open(&project.uri("outer/main.rue"), SOURCE).await;
    client.sync().await;

    project.remove(path);
    client.watched(&[(&scratch, DELETED)]).await;
    client.sync().await;
    project.write(path, source);
    // Outer already sees the new file when its manifest changes. Root still has an error.
    client
        .watched(&[(&project.uri("outer/Rue.toml"), CHANGED)])
        .await;
    client.sync().await;
    client.watched(&[(&scratch, CREATED)]).await;
    let created = project.published(&client.sync().await);
    assert!(created.contains(&"main.rue: []".to_string()), "{created:?}");

    // Replacing a file in one batch also invalidates callers, even if the path never went away.
    project.write(path, OTHER);
    client
        .watched(&[(&scratch, DELETED), (&scratch, CREATED)])
        .await;
    let replaced = project.published(&client.sync().await);
    assert!(
        replaced.contains(&"main.rue: [1]".to_string()),
        "{replaced:?}"
    );
}

#[tokio::test]
async fn test_pending_edit_keeps_enclosing_project_order() {
    let root = format!("{MANIFEST}\n[lints]\nunnecessary_plus = \"allow\"\n");
    let project = nested_project(Some(&root));
    let path = "outer/inner/scratch.rue";
    let scratch = project.uri(path);
    let outer = project.uri("outer/main.rue");
    let mut client = Client::initialized().await;
    client.open(&project.uri("main.rue"), SOURCE).await;
    client.sync().await;
    client.open(&outer, SOURCE).await;
    client.sync().await;
    client.set_debounce(TIMEOUT);

    // Both notifications flush an edit to the last publisher.
    project.remove(path);
    client
        .change(&outer, 2, &[&format!("// pending\n{SOURCE}")])
        .await;
    client.watched(&[(&scratch, DELETED)]).await;
    let deleted = project.published(&client.sync().await);
    assert!(
        deleted.contains(&"outer/main.rue: [2]".to_string()),
        "{deleted:?}"
    );

    project.write(path, OTHER);
    client.change(&outer, 3, &[SOURCE]).await;
    client.watched(&[(&scratch, CREATED)]).await;
    let created = project.published(&client.sync().await);
    assert!(
        created.contains(&"outer/main.rue: [2]".to_string()),
        "{created:?}"
    );
}

#[tokio::test]
async fn test_close_after_delete_clears_all_enclosing_projects() {
    let root = format!("{MANIFEST}\n[lints]\nunnecessary_plus = \"allow\"\n");
    let project = nested_project(Some(&root));
    let path = "outer/inner/scratch.rue";
    let scratch = project.uri(path);
    let mut client = Client::initialized().await;
    for name in ["main.rue", "outer/main.rue"] {
        client.open(&project.uri(name), SOURCE).await;
        client.sync().await;
    }
    client.open(&scratch, OTHER).await;
    client.sync().await;
    assert_ne!(client.hover(&scratch, 0, 4).await, Value::Null);

    // Without a watcher, only the last provider is initially asked to refresh the file.
    project.remove(path);
    client.close(&scratch).await;
    let closed = project.published(&client.sync().await);
    assert!(closed.contains(&format!("{path}: []")), "{closed:?}");
    assert!(
        closed.contains(&"outer/main.rue: [2]".to_string()),
        "{closed:?}"
    );
    assert_eq!(client.hover(&scratch, 0, 4).await, Value::Null);
}

#[tokio::test]
async fn test_recover_outer_project_after_unreadable_file() {
    let project = nested_project(None);
    let outer = project.uri("outer/main.rue");
    let path = "outer/inner/bad.rue";
    let bad = project.uri(path);
    let mut client = Client::initialized().await;
    client.open(&outer, SOURCE).await;
    client.sync().await;
    for event in [DELETED, CHANGED] {
        project.write(path, [0xff, 0xfe]);
        client.watched(&[(&bad, CREATED)]).await;
        client.sync().await;
        assert_eq!(client.hover(&outer, 2, 6).await, Value::Null);

        if event == DELETED {
            project.remove(path);
        } else {
            project.write(path, OTHER);
        }
        client.watched(&[(&bad, event)]).await;
        let restored = project.published(&client.sync().await);
        assert!(
            restored.contains(&"outer/main.rue: [2]".to_string()),
            "{restored:?}"
        );
        assert_ne!(client.hover(&outer, 2, 6).await, Value::Null);
    }
}

#[tokio::test]
async fn test_corrected_file_recovers_each_failed_project() {
    let project = nested_project(Some(MANIFEST));
    let main = project.uri("main.rue");
    let mut client = Client::initialized().await;
    for uri in [&main, &project.uri("outer/main.rue")] {
        client.open(uri, SOURCE).await;
        client.sync().await;
    }

    let path = "outer/inner/bad.rue";
    let bad = project.uri(path);
    project.write(path, [0xff, 0xfe]);
    client.watched(&[(&bad, CREATED)]).await;
    client.sync().await;
    assert_eq!(client.hover(&main, 2, 6).await, Value::Null);

    // Outer has recovered by the time the change arrives, but root still needs to retry.
    project.write(path, OTHER);
    client
        .watched(&[(&project.uri("outer/Rue.toml"), CHANGED)])
        .await;
    client.sync().await;
    client.watched(&[(&bad, CHANGED)]).await;
    let restored = project.published(&client.sync().await);
    assert!(
        restored.contains(&"main.rue: [2]".to_string()),
        "{restored:?}"
    );
    assert_ne!(client.hover(&main, 2, 6).await, Value::Null);
}

#[tokio::test]
async fn test_recreation_keeps_inner_project_diagnostics() {
    let project = nested_project(None);
    let inner = "outer/inner/src/main.rue";
    project.write(
        "outer/inner/Rue.toml",
        "[compiler]\nentrypoint = \"src\"\nstd = false\n[lints]\nunnecessary_plus = \"allow\"\n",
    );
    let path = "outer/inner/scratch.rue";
    let scratch = project.uri(path);
    let mut client = Client::initialized().await;
    client.open(&project.uri("outer/main.rue"), SOURCE).await;
    client.sync().await;
    project.remove(path);
    client.watched(&[(&scratch, DELETED)]).await;
    client.sync().await;

    // Inner was published last. Its lint settings should still apply to the open file.
    client.open(&project.uri(inner), SOURCE).await;
    client.sync().await;
    project.write(path, OTHER);
    client.watched(&[(&scratch, CREATED)]).await;
    let created = project.published(&client.sync().await);
    assert!(created.contains(&format!("{inner}: []")), "{created:?}");
    assert!(created.contains(&format!("{path}: [2, 1]")), "{created:?}");

    // The inner file can also change in the same batch as an unrelated outer creation.
    project.write("outer/new.rue", OTHER);
    client
        .watched(&[
            (&project.uri("outer/new.rue"), CREATED),
            (&project.uri(inner), CHANGED),
        ])
        .await;
    let mixed = project.published(&client.sync().await);
    assert!(mixed.contains(&format!("{inner}: []")), "{mixed:?}");
}

#[tokio::test]
async fn test_watched_dot_rue_file() {
    let project = nested_project(None);
    let mut client = Client::initialized().await;
    client.open(&project.uri("outer/main.rue"), SOURCE).await;
    client.sync().await;
    // The compiler checks the suffix, so even this filename is included.
    let path = "outer/inner/.rue";
    project.write(path, OTHER);
    client.watched(&[(&project.uri(path), CREATED)]).await;
    let created = project.published(&client.sync().await);
    assert!(created.contains(&format!("{path}: [2, 1]")), "{created:?}");
}

#[cfg(unix)]
async fn symlinked_inner_project() -> (TempProject, Client) {
    let project = TempProject::with_manifest(
        None,
        &[
            ("outer/Rue.toml", MANIFEST),
            ("outer/main.rue", SOURCE),
            (
                "shared/Rue.toml",
                "[compiler]\nentrypoint = \"src\"\nstd = false\n",
            ),
            ("shared/src/main.rue", SOURCE),
            ("shared/scratch.rue", OTHER),
        ],
    );
    project.symlink("outer/sub/inner", "../../shared");
    project.symlink("alias", "outer");
    project.symlink("sub_alias", "outer/sub");
    let mut client = Client::new();
    client
        .initialize_with(json!({
            "capabilities": {},
            "workspaceFolders": [{ "uri": project.uri(""), "name": "workspace" }],
        }))
        .await;
    client.open(&project.uri("outer/main.rue"), SOURCE).await;
    client.sync().await;
    (project, client)
}

#[cfg(unix)]
#[tokio::test]
async fn test_recreated_file_in_symlinked_inner_project() {
    let (project, mut client) = symlinked_inner_project().await;
    for path in [
        "shared/scratch.rue",
        "outer/sub/inner/scratch.rue",
        "alias/sub/inner/scratch.rue",
        "sub_alias/inner/scratch.rue",
    ] {
        let scratch = project.uri(path);
        let hover = client.hover(&scratch, 0, 4).await;
        assert_ne!(hover, Value::Null);
        project.remove(path);
        client.watched(&[(&scratch, DELETED)]).await;
        let deleted = project.published(&client.sync().await);
        assert!(
            deleted.contains(&"shared/scratch.rue: []".to_string()),
            "{path}: {deleted:?}"
        );
        assert_eq!(client.hover(&scratch, 0, 4).await, Value::Null);

        project.write(path, OTHER);
        client.watched(&[(&scratch, CREATED)]).await;
        let created = project.published(&client.sync().await);
        assert!(
            created.contains(&"shared/scratch.rue: [2, 1]".to_string()),
            "{path}: {created:?}"
        );
        assert_eq!(client.hover(&scratch, 0, 4).await, hover);
    }
}

#[cfg(unix)]
#[tokio::test]
async fn test_recreated_directory_symlink_target() {
    let (project, mut client) = symlinked_inner_project().await;
    // Loading can stop at another dangling link before it even reaches sub/inner.
    project.write("shared/empty/marker", "");
    project.symlink("outer/first", "../shared/empty");
    client
        .watched(&[(&project.uri("outer/Rue.toml"), CHANGED)])
        .await;
    client.sync().await;
    let scratch = project.uri("shared/scratch.rue");
    let hover = client.hover(&scratch, 0, 4).await;
    assert_ne!(hover, Value::Null);

    // This reload finds the same project through a different alias.
    project.remove("shared");
    client
        .watched(&[
            (&project.uri("alias/Rue.toml"), CHANGED),
            (&scratch, DELETED),
        ])
        .await;
    client.sync().await;
    assert_eq!(client.hover(&scratch, 0, 4).await, Value::Null);

    project.write("shared/empty/marker", "");
    project.write("shared/scratch.rue", OTHER);
    client.watched(&[(&scratch, CREATED)]).await;
    let created = project.published(&client.sync().await);
    assert!(
        created.contains(&"shared/scratch.rue: [2, 1]".to_string()),
        "{created:?}"
    );
    assert_eq!(client.hover(&scratch, 0, 4).await, hover);
}

#[cfg(unix)]
#[tokio::test]
async fn test_new_directory_link_before_its_target_exists() {
    let (project, mut client) = symlinked_inner_project().await;
    project.symlink("outer/another", "../other");
    client
        .watched(&[(&project.uri("outer/Rue.toml"), CHANGED)])
        .await;
    client.sync().await;

    let scratch = project.uri("other/scratch.rue");
    project.write("other/scratch.rue", OTHER);
    client.watched(&[(&scratch, CREATED)]).await;
    client.sync().await;
    assert_ne!(client.hover(&scratch, 0, 4).await, Value::Null);
}

#[cfg(unix)]
#[tokio::test]
async fn test_watched_targets_follow_directory_symlink_changes() {
    let (project, mut client) = symlinked_inner_project().await;

    // The first event after the switch can come from the new target.
    project.remove("outer/sub/inner");
    project.write("other/scratch.rue", OTHER);
    project.symlink("outer/sub/inner", "../../other");
    let scratch = project.uri("other/scratch.rue");
    client.watched(&[(&scratch, CREATED)]).await;
    let changed = project.published(&client.sync().await);
    assert!(
        changed.contains(&"shared/scratch.rue: []".to_string()),
        "{changed:?}"
    );
    assert!(
        changed.contains(&"other/scratch.rue: [2, 1]".to_string()),
        "{changed:?}"
    );

    // Even an empty target should still be watched.
    project.remove("other/scratch.rue");
    client.watched(&[(&scratch, DELETED)]).await;
    client.sync().await;
    project.write("other/scratch.rue", OTHER);
    client.watched(&[(&scratch, CREATED)]).await;
    client.sync().await;
    assert_ne!(client.hover(&scratch, 0, 4).await, Value::Null);

    // Neither a former target nor a removed link should trigger unrelated compiles.
    project.remove("outer/sub/inner");
    let compiles = client.compiles();
    for path in ["shared/new.rue", "other/new.rue"] {
        project.write(path, OTHER);
        client.watched(&[(&project.uri(path), CREATED)]).await;
        client.sync().await;
        assert_eq!(client.compiles(), compiles);
    }
}

#[tokio::test]
async fn test_open_file_compiled_only_by_an_outer_project() {
    let project = nested_project(Some(&format!(
        "{MANIFEST}\n[lints]\nunused_function = \"allow\"\n"
    )));
    let scratch = project.uri("outer/inner/scratch.rue");
    let outer = project.uri("outer/main.rue");

    let mut client = Client::initialized().await;
    // Both the root and outer projects compile scratch.rue. Only the most recent one,
    // outer, reports the unused function warning. Refresh it after compiling the root.
    let root = project.uri("main.rue");
    for uri in [&outer, &root, &outer] {
        client.open(uri, SOURCE).await;
        // Let the compile finish before closing the document can cancel it.
        client.sync().await;
        client.close(uri).await;
        client.sync().await;
    }
    client.open(&scratch, OTHER).await;
    client.sync().await;
    let hover = client.hover(&scratch, 0, 4).await;
    assert_ne!(hover, Value::Null);

    fill_closed_projects(&mut client, &project, CLOSED_PROJECTS).await;
    assert_eq!(client.hover(&scratch, 0, 4).await, hover);

    // Reopening the file must also bring back the compile if it was forgotten while closed.
    client.close(&scratch).await;
    fill_closed_projects(&mut client, &project, CLOSED_PROJECTS).await;
    assert_eq!(client.hover(&scratch, 0, 4).await, Value::Null);
    client.open(&scratch, "fn fresh() -> Int { 42 }").await;
    client.sync().await;
    let fresh = client.hover(&scratch, 0, 4).await;
    assert_ne!(fresh, Value::Null);
    assert_ne!(fresh, hover);

    // Closing discards the editor text and restores the error on disk.
    client.close(&scratch).await;
    let published = project.published(&client.sync().await);
    assert!(
        published.contains(&"outer/inner/scratch.rue: [2, 1]".to_string()),
        "{published:?}"
    );
    client.open(&scratch, OTHER).await;
    client.sync().await;
    assert_eq!(client.hover(&scratch, 0, 4).await, hover);
    client.close(&scratch).await;

    // A disk change should also restore the last provider after eviction.
    fill_closed_projects(&mut client, &project, CLOSED_PROJECTS).await;
    assert_eq!(client.hover(&scratch, 0, 4).await, Value::Null);
    project.write("outer/inner/scratch.rue", "fn fresh() -> Int { 42 }");
    client.watched(&[(&scratch, CHANGED)]).await;
    let published = project.published(&client.sync().await);
    assert!(
        published.contains(&"outer/inner/scratch.rue: [2]".to_string()),
        "{published:?}"
    );
    assert_eq!(client.hover(&scratch, 0, 4).await, fresh);

    // Both projects reported the file. Even with both compiles forgotten, its diagnostics
    // must be cleared when it's deleted.
    fill_closed_projects(&mut client, &project, CLOSED_PROJECTS).await;
    assert_eq!(client.hover(&scratch, 0, 4).await, Value::Null);
    project.remove("outer/inner/scratch.rue");
    client.watched(&[(&scratch, DELETED)]).await;
    let deleted = project.published(&client.sync().await);
    assert!(
        deleted.contains(&"outer/inner/scratch.rue: []".to_string()),
        "{deleted:?}"
    );
}

#[tokio::test]
async fn test_open_project_that_is_out_of_date_is_not_closed() {
    let edited = format!("// An edit\n{SOURCE}");
    let project = TempProject::with_manifest(
        None,
        &[("open/Rue.toml", MANIFEST), ("open/main.rue", SOURCE)],
    );
    let uri = project.uri("open/main.rue");

    let mut client = Client::initialized().await;
    fill_closed_projects(&mut client, &project, CLOSED_PROJECTS).await;
    assert_eq!(client.projects().await.len(), CLOSED_PROJECTS);
    client.set_debounce(TIMEOUT);

    // The project's first compile stops, since the document is edited
    let (started, release) = client.hold_compile();
    client.open(&uri, SOURCE).await;
    started.recv_timeout(TIMEOUT).unwrap();
    client.change(&uri, 2, &[&edited]).await;
    release.send(()).unwrap();

    // The one for a request doesn't stop, so it's kept, though it's out of date and so nothing is
    // published for it
    let (started, release) = client.hold_compile();
    let backend = client.backend();
    let compiled = backend.worker.run(None, |state| state.projects.len());
    started.recv_timeout(TIMEOUT).unwrap();
    backend.set_text(&uri, Some(SOURCE.to_string()));
    release.send(()).unwrap();

    assert_eq!(compiled.await.unwrap().unwrap(), CLOSED_PROJECTS + 1);
}

#[cfg(unix)]
#[tokio::test]
async fn test_project_with_a_file_open_through_a_symlink_is_not_closed() {
    let project = TempProject::with_manifest(
        None,
        &[
            ("a/Rue.toml", MANIFEST),
            ("a/shared.rue", SOURCE),
            ("b/Rue.toml", MANIFEST),
        ],
    );
    project.symlink("b/link.rue", "../a/shared.rue");
    let shared = project.uri("a/shared.rue");
    let link = project.uri("b/link.rue");

    let mut client = Client::initialized().await;
    client.open(&shared, SOURCE).await;
    client.open(&link, SOURCE).await;
    client.sync().await;

    // The other project is compiled last, so it answers for the file
    client.change(&shared, 2, &[OTHER]).await;
    client.sync().await;
    fill_closed_projects(&mut client, &project, CLOSED_PROJECTS).await;

    assert_eq!(client.projects().await.len(), CLOSED_PROJECTS + 2);
}

#[tokio::test]
async fn test_compilers_for_earlier_options_are_forgotten() {
    let manifest = |level: &str| format!("{MANIFEST}\n[lints]\nunused_binding = \"{level}\"\n");

    let project = TempProject::with_manifest(Some(&manifest("allow")), &[("main.rue", SOURCE)]);
    let uri = project.uri("main.rue");
    let manifest_uri = project.uri("Rue.toml");

    let mut client = Client::initialized().await;
    client.open(&uri, SOURCE).await;
    client.sync().await;
    assert_eq!(client.compilers(), 1);

    // Nothing uses the compiler for the first options anymore, so it's built again for them
    for (level, compilers) in [("deny", 2), ("allow", 3)] {
        project.write("Rue.toml", manifest(level));
        client.watched(&[(&manifest_uri, CHANGED)]).await;
        client.sync().await;
        assert_eq!(client.compilers(), compilers);
    }

    // One is kept for a project that can't be compiled, since it's tried again on each change
    project.remove("main.rue");
    for _ in 0..2 {
        client.watched(&[(&manifest_uri, CHANGED)]).await;
        client.sync().await;
        assert_eq!(client.compilers(), 3);
    }
}
