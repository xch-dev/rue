//! Helpers for suggesting names that a misspelled name might have meant, attached to diagnostics as
//! their `candidates`.

/// The most candidate names a diagnostic lists.
pub const MAX_CANDIDATES: usize = 8;

/// The edit distance between two strings, counted in characters: substitutions, insertions,
/// deletions, and a swap of two adjacent characters each count as one edit.
pub fn edit_distance(a: &str, b: &str) -> usize {
    let a: Vec<char> = a.chars().collect();
    let b: Vec<char> = b.chars().collect();

    // `prev_prev` is the row before `prev`, for swaps. It starts as a buffer of the right length,
    // since the rows rotate through the three of them.
    let mut prev_prev = vec![0; b.len() + 1];
    let mut prev: Vec<usize> = (0..=b.len()).collect();
    let mut current = vec![0; b.len() + 1];

    for (i, &ca) in a.iter().enumerate() {
        current[0] = i + 1;

        for (j, &cb) in b.iter().enumerate() {
            current[j + 1] = if ca == cb {
                prev[j]
            } else {
                (prev[j] + 1).min(current[j] + 1).min(prev[j + 1] + 1)
            };

            // A swap of two adjacent characters
            if i > 0 && j > 0 && ca == b[j - 1] && a[i - 1] == cb {
                current[j + 1] = current[j + 1].min(prev_prev[j - 1] + 1);
            }
        }

        std::mem::swap(&mut prev_prev, &mut prev);
        std::mem::swap(&mut prev, &mut current);
    }

    prev[b.len()]
}

/// The candidate names closest to `name`, for a "did you mean" suggestion: those within an edit
/// distance of a third of the name's length (at least 1, but less than the length, so a
/// one-letter name only matches a case change), best first, at most `max_count` of them. The
/// comparison ignores case, so `CONFIG` finds `config`, and the exact name itself is never
/// suggested.
pub fn closest_matches(
    name: &str,
    candidates: impl IntoIterator<Item = String>,
    max_count: usize,
) -> Vec<String> {
    let name_len = name.chars().count();
    let threshold = (name_len / 3).max(1).min(name_len.saturating_sub(1));
    let folded = name.to_lowercase();

    let mut matches: Vec<(usize, String)> = candidates
        .into_iter()
        .filter(|candidate| candidate != name)
        .filter(|candidate| {
            // The distance is at least the difference in length, so names of a very different
            // length can be skipped without measuring the distance
            candidate.chars().count().abs_diff(name_len) <= threshold
        })
        .map(|candidate| {
            let distance = edit_distance(&folded, &candidate.to_lowercase());
            (distance, candidate)
        })
        .filter(|(distance, _)| *distance <= threshold)
        .collect();

    matches.sort_by(|(a_distance, a_name), (b_distance, b_name)| {
        a_distance.cmp(b_distance).then(a_name.cmp(b_name))
    });
    matches.truncate(max_count);

    matches.into_iter().map(|(_, name)| name).collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn candidates(names: &[&str]) -> Vec<String> {
        names.iter().map(ToString::to_string).collect()
    }

    #[test]
    fn edit_distance_counts_edits() {
        assert_eq!(edit_distance("", ""), 0);
        assert_eq!(edit_distance("abc", "abc"), 0);
        assert_eq!(edit_distance("amout", "amount"), 1);
        assert_eq!(edit_distance("kitten", "sitting"), 3);
        assert_eq!(edit_distance("héllo", "hello"), 1);
        // A swap of two adjacent characters is one edit
        assert_eq!(edit_distance("rtae", "rate"), 1);
    }

    #[test]
    fn closest_matches_are_best_first_and_capped() {
        // `amount` and `amour` are both one edit from `amout`, so the name breaks the tie, and
        // `amount` is last in the input
        let names = candidates(&["zz", "amour", "parent_coin_info", "amount", "am"]);

        assert_eq!(
            closest_matches("amout", names.clone(), 8),
            ["amount", "amour"]
        );
        // The exact name itself is never suggested
        assert_eq!(closest_matches("amount", names.clone(), 8), ["amour"]);
        // At most `max_count` matches
        assert_eq!(closest_matches("amout", names, 1), ["amount"]);
        // Nothing beyond the distance threshold
        assert!(closest_matches("zzzzzzzz", candidates(&["amount"]), 8).is_empty());
    }

    #[test]
    fn closest_matches_respect_the_threshold_boundary() {
        // `abcdef` is 6 letters, so the threshold is 2: `abcdeg` (1 edit) and `abcdxy` (2 edits)
        // are in, `abxxyz` (4 edits) is out
        let names = candidates(&["abcdeg", "abcdxy", "abxxyz"]);
        assert_eq!(closest_matches("abcdef", names, 8), ["abcdeg", "abcdxy"]);
    }

    #[test]
    fn a_one_letter_name_matches_nothing() {
        // A replacement of the whole name isn't a spelling mistake
        assert!(closest_matches("x", candidates(&["a", "y", "z"]), 8).is_empty());
        // But a two-letter name still matches a one-letter one
        assert_eq!(closest_matches("xs", candidates(&["y", "x"]), 8), ["x"]);
    }

    #[test]
    fn closest_matches_ignores_case() {
        assert_eq!(
            closest_matches("CONFIG", candidates(&["config"]), 8),
            ["config"]
        );
        assert_eq!(closest_matches("int", candidates(&["Int"]), 8), ["Int"]);
        assert_eq!(closest_matches("X", candidates(&["x", "y"]), 8), ["x"]);
        assert_eq!(
            closest_matches("config", candidates(&["CONFIG"]), 8),
            ["CONFIG"]
        );
    }

    #[test]
    fn closest_matches_ranks_by_distance_then_name() {
        // Distance order differs from both alphabetical and input order
        assert_eq!(
            closest_matches("ratess", candidates(&["aatess", "gates", "rates"]), 8),
            ["aatess", "rates", "gates"]
        );
        assert_eq!(
            closest_matches("abcdef", candidates(&["aacdxf", "zbcdef"]), 8),
            ["zbcdef", "aacdxf"]
        );
    }

    #[test]
    fn closest_matches_threshold_boundaries() {
        // 6 letters: threshold 2. 3 edits is out, for a length that's a multiple of 3 and one that isn't
        assert!(closest_matches("abcdef", candidates(&["abcxyz"]), 8).is_empty());
        assert!(closest_matches("abcde", candidates(&["abcxy"]), 8).is_empty());
        // Lengths are in characters, not bytes
        assert_eq!(
            closest_matches("abc", candidates(&["ééc", "ébc"]), 8),
            ["ébc"]
        );
        assert!(closest_matches("ééé", candidates(&["éab"]), 8).is_empty());
        assert_eq!(closest_matches("ééxé", candidates(&["éééé"]), 8), ["éééé"]);
        assert_eq!(closest_matches("abx", candidates(&["ab€"]), 8), ["ab€"]);
    }

    #[test]
    fn edit_distance_swap_needs_both_letters() {
        // A swap of adjacent characters is one edit...
        assert_eq!(edit_distance("ab", "ba"), 1);
        // ...but only when the two characters actually swap
        assert_eq!(edit_distance("ab", "cba"), 2);
        assert_eq!(edit_distance("bc", "ca"), 2);
    }
}
