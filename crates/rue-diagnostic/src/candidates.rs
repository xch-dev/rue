//! Helpers for suggesting names that a misspelled name might have meant, attached to diagnostics as
//! their `candidates`.

/// The most candidate names a diagnostic lists.
pub const MAX_CANDIDATES: usize = 8;

/// The most edits that a name can be away from a candidate, however long it is.
const MAX_DISTANCE: usize = 8;

/// The edit distance between two strings, if it's at most `max`: substitutions, insertions,
/// deletions, and a swap of two adjacent characters each count as one edit.
fn edit_distance(a: &[char], b: &[char], max: usize) -> Option<usize> {
    if a.len().abs_diff(b.len()) > max {
        return None;
    }

    // Anything more than `max` is the same. Only the cells that are at most `max` away from the
    // diagonal can be less, so the others aren't worked out.
    let over = max + 1;

    // `prev_prev` is the row before `prev`, for swaps
    let mut prev_prev = vec![over; b.len() + 1];
    let mut prev: Vec<usize> = (0..=b.len()).map(|j| j.min(over)).collect();
    let mut current = vec![over; b.len() + 1];

    for (i, &ca) in a.iter().enumerate() {
        let start = i.saturating_sub(max);
        let end = (i + max + 1).min(b.len());

        // The cells next to the ones that are worked out, which the next row can read
        current[start] = if start == 0 { (i + 1).min(over) } else { over };
        if end < b.len() {
            current[end + 1] = over;
        }

        let mut least = current[start];

        for j in start..end {
            let cb = b[j];

            let mut distance = if ca == cb {
                prev[j]
            } else {
                1 + prev[j].min(current[j]).min(prev[j + 1])
            };

            // A swap of two adjacent characters
            if i > 0 && j > 0 && ca == b[j - 1] && a[i - 1] == cb {
                distance = distance.min(prev_prev[j - 1] + 1);
            }

            current[j + 1] = distance.min(over);
            least = least.min(distance);
        }

        // A swap reads the row before the last one, so both have to be too far away
        if least > max && prev.iter().all(|&distance| distance > max) {
            return None;
        }

        std::mem::swap(&mut prev_prev, &mut prev);
        std::mem::swap(&mut prev, &mut current);
    }

    Some(prev[b.len()]).filter(|&distance| distance <= max)
}

/// The candidate names closest to `name`, for a "did you mean" suggestion: those within an edit
/// distance of a third of the name's length (at least 1, but less than the length, so a
/// one-letter name only matches a case change, and at most [`MAX_DISTANCE`]), best first, at most
/// `max_count` of them. The comparison ignores case, so `CONFIG` finds `config`, and the exact name
/// itself is never suggested.
pub fn closest_matches(
    name: &str,
    candidates: impl IntoIterator<Item = String>,
    max_count: usize,
) -> Vec<String> {
    let name_len = name.chars().count();
    let threshold = (name_len / 3)
        .max(1)
        .min(name_len.saturating_sub(1))
        .min(MAX_DISTANCE);
    let folded: Vec<char> = name.to_lowercase().chars().collect();

    let mut matches: Vec<(usize, String)> = candidates
        .into_iter()
        .filter(|candidate| candidate != name)
        .filter_map(|candidate| {
            // Most names are too different in length, which is quicker to find out
            if candidate.chars().count().abs_diff(name_len) > threshold {
                return None;
            }

            let other: Vec<char> = candidate.to_lowercase().chars().collect();
            Some((edit_distance(&folded, &other, threshold)?, candidate))
        })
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

    /// The distance, however far apart the strings are.
    fn distance(a: &str, b: &str) -> usize {
        let (a, b): (Vec<char>, Vec<char>) = (a.chars().collect(), b.chars().collect());
        super::edit_distance(&a, &b, a.len().max(b.len())).unwrap()
    }

    /// With a lower limit, the distance is the same if it's within the limit, and otherwise none.
    #[test]
    fn edit_distance_stops_at_the_limit() {
        // Every string of up to 5 of the letters
        let mut strings = vec![Vec::new()];
        let mut start = 0;
        for _ in 0..5 {
            let end = strings.len();
            for i in start..end {
                for letter in ['a', 'b', 'c'] {
                    let mut longer = strings[i].clone();
                    longer.push(letter);
                    strings.push(longer);
                }
            }
            start = end;
        }

        for a in &strings {
            for b in &strings {
                let full = super::edit_distance(a, b, 5).unwrap();
                for max in 0..5 {
                    assert_eq!(
                        super::edit_distance(a, b, max),
                        (full <= max).then_some(full),
                        "{a:?} {b:?} {max}"
                    );
                }
            }
        }
    }

    /// The time depends on how many edits are allowed rather than on the square of the length.
    #[test]
    fn long_names_are_compared_quickly() {
        let long = "ab".repeat(50_000);
        let typo = format!("{long}x");
        assert_eq!(
            closest_matches(&long, [typo.clone(), "b".repeat(100_000)], 8),
            [typo]
        );
    }

    #[test]
    fn edit_distance_counts_edits() {
        assert_eq!(distance("", ""), 0);
        assert_eq!(distance("abc", "abc"), 0);
        assert_eq!(distance("amout", "amount"), 1);
        assert_eq!(distance("kitten", "sitting"), 3);
        assert_eq!(distance("héllo", "hello"), 1);
        // A swap of two adjacent characters is one edit
        assert_eq!(distance("rtae", "rate"), 1);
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
        assert_eq!(distance("ab", "ba"), 1);
        // ...but only when the two characters actually swap
        assert_eq!(distance("ab", "cba"), 2);
        assert_eq!(distance("bc", "ca"), 2);
    }
}
