//! Reuse Nucleo's matcher for candidate scoring and highlight positions.

use crate::EmacsString;
use emacs::{defun, Env, Result, Value};
use nucleo_matcher::pattern::{CaseMatching, Pattern};
use nucleo_matcher::{Config, Matcher, Utf32Str};
use unicode_segmentation::UnicodeSegmentation;

pub(crate) fn new_matcher() -> Matcher {
    Matcher::new(Config::DEFAULT.match_paths())
}

pub(crate) fn case_matching(ignore_case: bool) -> CaseMatching {
    if ignore_case {
        CaseMatching::Ignore
    } else {
        CaseMatching::Respect
    }
}

/// Return (HEADS . OFFSETS) for Emacs case matching on TEXT.
/// When requested, OFFSETS maps grapheme indices to character positions.
/// Omit the map when every grapheme occupies one character.
#[defun]
fn grapheme_heads<'e>(env: &'e Env, text: EmacsString, offsets: Value<'e>) -> Result<Value<'e>> {
    let mut buffer = Vec::new();
    let candidate = Utf32Str::new(&text, &mut buffer);
    let heads: String = candidate.chars().collect();
    if !offsets.is_not_nil() || candidate.len() == text.chars().count() {
        return env.cons(heads, ());
    }
    let positions = env.make_vector(candidate.len(), 0)?;
    let mut start = 0;
    for (index, grapheme) in text.graphemes(true).enumerate() {
        positions.set(index, start)?;
        start += grapheme.chars().count();
    }
    env.cons(heads, positions)
}

// Only the top matches need positions. Terms can overlap or occur out of order.
pub(crate) fn matched_indices(
    pattern: &Pattern,
    text: &str,
    matcher: &mut Matcher,
) -> Option<Vec<u32>> {
    let mut indices = Vec::new();
    let mut buffer = Vec::new();
    let candidate = Utf32Str::new(text, &mut buffer);
    pattern.indices(candidate, matcher, &mut indices)?;
    indices.sort_unstable();
    indices.dedup();

    // Nucleo indexes graphemes. Emacs text properties index characters.
    // Walk only as far as the last match, without allocating an offset table.
    if !text.is_ascii() && candidate.len() != text.chars().count() {
        let mut graphemes = text.graphemes(true);
        let mut position = 0;
        let mut offset = 0;
        for index in &mut indices {
            while position < *index {
                offset += graphemes.next()?.chars().count() as u32;
                position += 1;
            }
            *index = offset;
        }
    }
    Some(indices)
}

#[cfg(test)]
mod tests {
    use super::*;
    use nucleo_matcher::pattern::Normalization;

    fn assert_native_match(query: &str, text: &str, expected: Option<Vec<u32>>) {
        let pattern = Pattern::parse(query, CaseMatching::Respect, Normalization::Smart);
        let matcher = &mut new_matcher();
        let score = pattern.score(Utf32Str::new(text, &mut Vec::new()), matcher);
        assert_eq!(score.is_some(), expected.is_some(), "{query:?} on {text:?}");
        assert_eq!(
            matched_indices(&pattern, text, matcher),
            expected,
            "{query:?} on {text:?}"
        );
    }

    #[test]
    fn unicode_patterns_only_unescape_spaces() {
        assert_native_match(r"C:\日本", r"C:\日本", Some(vec![0, 1, 2, 3, 4]));
        assert_native_match(r"日\ 語", "日 語", Some(vec![0, 1, 2]));
        assert_native_match(r"日\\x", r"日\\x", Some(vec![0, 1, 2, 3]));
        assert_native_match(r"日\", r"日\", Some(vec![0, 1]));
        assert_native_match(r"日\x", "日x", None);
    }

    #[test]
    fn ascii_grapheme_heads_match_ascii_and_unicode_candidates() {
        // There is no single precomposed x with an acute accent.
        for text in ["xb", "xb日"] {
            assert_native_match("x\u{301}b", text, Some(vec![0, 1]));
        }
    }

    #[test]
    fn composed_and_decomposed_queries_keep_the_same_accents() {
        for query in ["が", "か\u{3099}"] {
            assert_native_match(query, "が", Some(vec![0]));
            assert_native_match(query, "か\u{3099}", Some(vec![0]));
            assert_native_match(query, "か", None);
        }
        for query in ["áb", "a\u{301}b"] {
            assert_native_match(query, "áb", Some(vec![0, 1]));
            assert_native_match(query, "a\u{301}b", Some(vec![0, 2]));
            assert_native_match(query, "ab", None);
            assert_native_match(query, "ab日", None);
        }
    }

    #[test]
    fn decomposed_accents_preserve_adjacent_matches() {
        for (text, end) in [("áb", 1), ("a\u{301}b", 2), ("a\u{301}b日", 2)] {
            assert_native_match("^ab", text, Some(vec![0, end]));
            assert_native_match("'ab", text, Some(vec![0, end]));
            assert_native_match("!ab", text, None);
        }
    }

    #[test]
    fn highlight_offsets_count_emacs_characters() {
        assert_native_match("b", "か\u{3099}b1", Some(vec![2]));
        assert_native_match("b", "👩‍💻b1", Some(vec![3]));
        assert_native_match("abc", "a\u{301}b👩‍💻c", Some(vec![0, 2, 6]));
    }

    #[test]
    fn accented_queries_fold_lowercase_variants_across_gaps() {
        let mut matcher = new_matcher();
        // The accent disables smart normalization, but not case folding.
        for (query, text) in [("éµ", "é-µ"), ("éσ", "é-ς"), ("és", "é-ſ")] {
            let pattern = Pattern::parse(query, CaseMatching::Ignore, Normalization::Smart);
            assert_eq!(
                matched_indices(&pattern, text, &mut matcher),
                Some(vec![0, 2]),
                "{query:?} on {text:?}"
            );
        }
        assert_native_match("éσ", "é-ς", None);
    }

    #[test]
    fn unicode_suffix_preserves_path_boundary_scores() {
        let mut matcher = new_matcher();
        for (query, stem, expected) in [
            ("a", "data/archive-", vec![5]),
            ("'ar", "share/archive-", vec![6, 7]),
        ] {
            let pattern = Pattern::parse(query, CaseMatching::Respect, Normalization::Smart);
            let ascii = format!("{stem}en.txt");
            let unicode = format!("{stem}日本.txt");
            let score = pattern.score(Utf32Str::new(&ascii, &mut Vec::new()), &mut matcher);
            assert_eq!(
                pattern.score(Utf32Str::new(&unicode, &mut Vec::new()), &mut matcher),
                score,
                "{query:?} on {unicode:?}"
            );
            assert_eq!(
                matched_indices(&pattern, &unicode, &mut matcher),
                Some(expected)
            );
        }
    }

    #[test]
    fn stroked_letters_keep_both_cases_in_case_insensitive_searches() {
        let mut matcher = new_matcher();
        for (upper, lower, plain) in [("Ⱥ", "ⱥ", "a"), ("Ⱦ", "ⱦ", "t")] {
            for query in [upper, lower, plain] {
                let pattern = Pattern::parse(query, CaseMatching::Ignore, Normalization::Smart);
                for text in [upper, lower] {
                    assert_eq!(
                        matched_indices(&pattern, text, &mut matcher),
                        Some(vec![0]),
                        "{query:?} on {text:?}"
                    );
                }
                if query != plain {
                    assert_eq!(matched_indices(&pattern, plain, &mut matcher), None);
                }
            }
            assert_native_match(upper, lower, None);
        }
    }

    #[test]
    fn normalization_uses_mappings_from_each_table() {
        use nucleo_matcher::chars::normalize;

        assert_eq!(normalize('ä'), 'a');
        assert_eq!(normalize('ᴄ'), 'C');
        assert_eq!(normalize('ế'), 'e');
        assert_eq!(normalize('ỷ'), 'y');
        assert_eq!(normalize('ⁱ'), 'i');
        assert_eq!(normalize('⁴'), '⁴');
        assert_eq!(normalize('ⱥ'), 'a');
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
        let indices = matched_indices(&pattern, "xfoox", &mut new_matcher());

        assert_eq!(indices, Some(vec![1, 2, 3]));
    }

    #[test]
    fn consecutive_matches_have_independent_positions() {
        let pattern = Pattern::parse("foo", CaseMatching::Respect, Normalization::Smart);
        let mut matcher = new_matcher();
        let first = matched_indices(&pattern, "xfoox", &mut matcher);
        let second = matched_indices(&pattern, "foo", &mut matcher);

        assert_eq!(first, Some(vec![1, 2, 3]));
        assert_eq!(second, Some(vec![0, 1, 2]));
    }
}
