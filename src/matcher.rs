//! Reuse Nucleo's matcher for candidate scoring and highlight positions.

use std::cell::RefCell;

use nucleo_matcher::pattern::{CaseMatching, Pattern};
use nucleo_matcher::{Config, Matcher, Utf32Str};

#[derive(Default)]
pub(crate) struct MatchIndicesScratch {
    utf32_buf: Vec<char>,
    indices: Vec<u32>,
}

pub(crate) fn case_matching(ignore_case: bool) -> CaseMatching {
    if ignore_case {
        CaseMatching::Ignore
    } else {
        CaseMatching::Respect
    }
}

thread_local! {
    /// Matcher cached on the main Emacs thread for serial scoring and
    /// for the small post-sort indices pass.  Reused across module
    /// invocations so that we do not pay for `Matcher::new` per call.
    static MATCHER: RefCell<Matcher> =
        RefCell::new(Matcher::new(Config::DEFAULT.match_paths()));
}

pub(crate) fn with_matcher<T>(function: impl FnOnce(&mut Matcher) -> T) -> T {
    MATCHER.with(|matcher| function(&mut matcher.borrow_mut()))
}

/// Compute the highlight indices for one already-matched candidate.
///
/// `pattern.indices` re-runs the dynamic-programming match in order to
/// record positions, but the call only happens for the at most
/// `highlight_limit` top-ranked candidates and so its cost is bounded
/// by a small constant (default 25) regardless of the candidate-set
/// size.  The scratch vectors are reused across top-info entries so
/// the bounded second pass does not allocate fresh UTF-32 or index
/// buffers per highlighted candidate.  Score and indices share the
/// underlying algorithm; coalescing them into a single per-candidate
/// call would force storing indices for every match instead of just for
/// the top-ranked few, so the deliberate two-phase shape is retained.
pub(crate) fn matched_indices_into<'a>(
    pattern: &Pattern,
    text: &str,
    matcher: &mut Matcher,
    scratch: &'a mut MatchIndicesScratch,
) -> Option<&'a [u32]> {
    scratch.indices.clear();
    pattern.indices(
        Utf32Str::new(text, &mut scratch.utf32_buf),
        matcher,
        &mut scratch.indices,
    )?;
    scratch.indices.sort_unstable();
    scratch.indices.dedup();
    Some(&scratch.indices)
}

#[cfg(test)]
fn matched_indices(pattern: &Pattern, text: &str, matcher: &mut Matcher) -> Option<Vec<u32>> {
    let mut scratch = MatchIndicesScratch::default();
    matched_indices_into(pattern, text, matcher, &mut scratch).map(Vec::from)
}

#[cfg(test)]
mod tests {
    use super::*;
    use nucleo_matcher::pattern::Normalization;

    fn assert_native_match(query: &str, text: &str, expected: Option<Vec<u32>>) {
        let pattern = Pattern::parse(query, CaseMatching::Respect, Normalization::Smart);
        with_matcher(|matcher| {
            let score = pattern.score(Utf32Str::new(text, &mut Vec::new()), matcher);
            assert_eq!(score.is_some(), expected.is_some(), "{query:?} on {text:?}");
            assert_eq!(
                matched_indices(&pattern, text, matcher),
                expected,
                "{query:?} on {text:?}"
            );
        });
    }

    #[test]
    fn normalization_uses_mappings_from_all_three_tables() {
        use nucleo_matcher::chars::normalize;

        assert_eq!(normalize('ä'), 'a');
        assert_eq!(normalize('ᴄ'), 'C');
        assert_eq!(normalize('ế'), 'e');
        assert_eq!(normalize('ỷ'), 'y');
        assert_eq!(normalize('ⁱ'), 'i');
        assert_eq!(normalize('⁴'), '⁴');
    }

    #[test]
    fn normalization_preserves_letters_previously_lost_in_comments() {
        use nucleo_matcher::chars::normalize;

        for (letter, expected) in [
            ('ḻ', 'l'),
            ('ṙ', 'r'),
            ('ṷ', 'u'),
            ('ẇ', 'w'),
            ('ẓ', 'z'),
            ('ẻ', 'e'),
            ('ỹ', 'y'),
            ('ₙ', 'n'),
        ] {
            assert_eq!(normalize(letter), expected, "{letter}");
        }
    }

    #[test]
    fn generated_mappings_preserve_search_specific_variants() {
        use nucleo_matcher::chars::normalize;

        // Some non-ASCII bases have accented forms of their own.
        for (variants, expected) in [("ØǾ", 'O'), ("øǿ", 'o'), ("ſẛ", 's'), ("ɐẚ", 'a')] {
            for letter in variants.chars() {
                assert_eq!(normalize(letter), expected, "{letter}");
            }
        }
        // Neither a titlecase digraph nor a Roman numeral is a single Latin letter.
        assert_eq!(normalize('ǅ'), 'ǅ');
        assert_eq!(normalize('Ⅳ'), 'Ⅳ');
    }

    #[test]
    fn normalization_respects_case_and_keeps_non_letter_symbols_distinct() {
        use nucleo_matcher::chars::normalize;

        assert_native_match("Lodz", "Łódź", Some(vec![0, 1, 2, 3]));
        assert_native_match("lodz", "Łódź", None);
        assert_native_match("Cu", "Čǖ", Some(vec![0, 1]));
        assert_native_match("nax", "ⁿₐₓ", Some(vec![0, 1, 2]));
        for letter in ['Æ', 'Œ', '⁴', '₊', 'Ω', '日'] {
            assert_eq!(normalize(letter), letter);
        }
    }

    #[test]
    fn unicode_substring_matches_at_last_possible_position() {
        assert_native_match("'東京", "東京都東京", Some(vec![0, 1]));
        assert_native_match("'東京", "新東京", Some(vec![1, 2]));
        assert_native_match("'ab", "新ab", Some(vec![1, 2]));
    }

    #[test]
    fn unicode_exclusion_rejects_terminal_substring() {
        assert_native_match("!東京", "新東京", None);
        assert_native_match("!東京", "新東西", Some(vec![]));
    }

    #[test]
    fn case_sensitive_ascii_prefix_and_suffix_match_longer_candidates() {
        assert_native_match("^Foo", "FooBar", Some(vec![0, 1, 2]));
        assert_native_match("Bar$", "FooBar", Some(vec![3, 4, 5]));
        assert_native_match("^foo", "FooBar", None);
        assert_native_match("bar$", "FooBar", None);
    }

    #[test]
    fn matched_indices_returns_sorted_unique_positions() {
        let pattern = Pattern::parse("foo", CaseMatching::Respect, Normalization::Smart);
        let indices = with_matcher(|matcher| matched_indices(&pattern, "xfoox", matcher));

        assert_eq!(indices, Some(vec![1, 2, 3]));
    }

    #[test]
    fn matched_indices_scratch_clears_between_candidates() {
        let pattern = Pattern::parse("foo", CaseMatching::Respect, Normalization::Smart);
        let mut scratch = MatchIndicesScratch::default();

        let first = with_matcher(|matcher| {
            matched_indices_into(&pattern, "xfoox", matcher, &mut scratch).map(Vec::from)
        });
        let second = with_matcher(|matcher| {
            matched_indices_into(&pattern, "foo", matcher, &mut scratch).map(Vec::from)
        });

        assert_eq!(first, Some(vec![1, 2, 3]));
        assert_eq!(second, Some(vec![0, 1, 2]));
    }
}
