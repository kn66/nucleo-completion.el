//! Japanese reading expansion shared by native matching and the regexp API.
use std::collections::{BTreeSet, HashMap};
use std::sync::{Arc, OnceLock};

use rustmigemo::migemo::{
    compact_dictionary::CompactDictionary,
    compact_dictionary_builder,
    query::query_a_word_with_generator,
    regex_generator::{RegexGeneratorTrait, RegexOperator},
    ternary_regex_generator::TernaryRegexGenerator,
};

use crate::filename::{self, FilenameExtension};
use crate::languages::{regexp_alternatives, MAX_REGEXP_BYTES, MAX_TERM_CHARACTERS};

static BUNDLED: OnceLock<CompactDictionary> = OnceLock::new();
static UNIDIC: OnceLock<CompactDictionary> = OnceLock::new();
static ABBREVIATIONS: OnceLock<CompactDictionary> = OnceLock::new();

pub struct MigemoDictionary(pub CompactDictionary);

impl emacs::Transfer for MigemoDictionary {}

fn valid_reading(term: &str) -> bool {
    let mut bytes = term.bytes();
    if !bytes.next().is_some_and(|byte| byte.is_ascii_alphabetic()) {
        return false;
    }
    term.bytes().zip(bytes).all(|(previous, byte)| {
        byte.is_ascii_alphabetic()
            || byte == b'-'
            || (byte == b'\'' && previous.eq_ignore_ascii_case(&b'n'))
    })
}

struct MigemoTerm<'a> {
    literal: &'a str,
    leading: &'a str,
    reading: &'a str,
    attached: &'a str,
    extension: &'a str,
}

impl<'a> MigemoTerm<'a> {
    fn parse(term: &'a str) -> Option<Self> {
        if term.len() > filename::MAX_FILENAME_QUERY_CHARACTERS {
            return None;
        }
        // A leading number (and optional separator) belongs to the filename,
        // not the romanized reading. Keep it adjacent to each expansion.
        let (leading, rest) = filename::split_leading_number(term);
        let mut suffix_start = rest
            .find(|c: char| c.is_ascii_digit() || c == '.' || c == '_')
            .unwrap_or(rest.len());
        if suffix_start > MAX_TERM_CHARACTERS {
            if let Some(hyphen) = rest[..suffix_start]
                .match_indices('-')
                .map(|(index, _)| index)
                .rfind(|&index| index <= MAX_TERM_CHARACTERS && valid_reading(&rest[..index]))
            {
                suffix_start = hyphen;
            }
        }
        let (reading, suffix) = rest.split_at(suffix_start);
        if reading.len() > MAX_TERM_CHARACTERS || !valid_reading(reading) {
            return None;
        }
        // Attached characters stay adjacent; a bare extension may follow a longer stem.
        let (attached, extension) = filename::split_suffix(suffix)?;
        Some(Self {
            literal: &term[..term.len() - extension.len()],
            leading,
            reading,
            attached,
            extension,
        })
    }

    fn readings(&self) -> impl Iterator<Item = (&'a str, &'a str)> + '_ {
        // Keep the whole romaji reading for long vowels. Also try each
        // plausible hyphen as the start of a literal filename suffix.
        let separated = self.reading.match_indices('-').filter_map(|(index, _)| {
            let attached = &self.literal[self.leading.len() + index..];
            attached
                .trim_start_matches('-')
                .as_bytes()
                .first()
                .is_some_and(u8::is_ascii_alphanumeric)
                .then_some((&self.reading[..index], attached))
        });
        std::iter::once((self.reading, self.attached)).chain(separated)
    }
}

struct MigemoWords<'a, F> {
    reading: &'a str,
    collect: F,
}

impl<F: FnMut(&[char])> RegexGeneratorTrait for MigemoWords<'_, F> {
    fn add(&mut self, word: &[char]) {
        if !word.iter().all(char::is_ascii) || word.iter().copied().eq(self.reading.chars()) {
            (self.collect)(word);
        }
    }

    fn generate(&self, _: &RegexOperator) -> String {
        String::new()
    }
}

fn expand_reading(reading: &str, extra: &[&MigemoDictionary], collect: impl FnMut(&[char])) {
    let bundled = BUNDLED.get_or_init(|| {
        CompactDictionary::new(&include_bytes!("../data/migemo-compact-dict").to_vec())
    });
    let unidic = UNIDIC.get_or_init(|| {
        CompactDictionary::new(&include_bytes!("../data/migemo-unidic-extra-dict").to_vec())
    });
    let abbreviations = ABBREVIATIONS.get_or_init(|| {
        // The abbreviated candidate can itself be the entire completion text.
        let entries = HashMap::from([("けいじ".to_owned(), vec!["軽自".to_owned()])]);
        CompactDictionary::new(&compact_dictionary_builder::build(entries))
    });
    let mut collector = MigemoWords { reading, collect };
    let dictionaries = [bundled, unidic, abbreviations]
        .into_iter()
        .chain(extra.iter().map(|dictionary| &dictionary.0));
    for dictionary in dictionaries {
        query_a_word_with_generator(
            reading,
            dictionary,
            &RegexOperator::EmacsNonNewline,
            &mut collector,
        );
    }
}

fn reading_words(term: &MigemoTerm<'_>, extra: &[&MigemoDictionary]) -> BTreeSet<(String, bool)> {
    let mut spellings = BTreeSet::new();
    for (reading, attached) in term.readings() {
        expand_reading(reading, extra, |word| {
            let mut spelling = term.leading.to_owned();
            spelling.extend(word);
            spelling.push_str(attached);
            spellings.insert((spelling, attached.is_empty()));
        });
    }
    spellings
}

fn expand(term: &MigemoTerm<'_>, extra: &[&MigemoDictionary]) -> Vec<(String, bool)> {
    // Keep short alternatives such as パート. With an attached literal and
    // a dotted suffix, each full spelling may have its own adjacent match.
    let mut prefixes: Vec<(String, bool)> = Vec::new();
    let mut last = [None, None];
    for (word, gap) in reading_words(term, extra) {
        let prefix = &mut last[usize::from(gap)];
        if (!gap && !term.extension.is_empty())
            || prefix.is_none_or(|index: usize| !word.starts_with(&prefixes[index].0))
        {
            *prefix = Some(prefixes.len());
            prefixes.push((word, gap));
        }
    }
    prefixes
}

// Independent reading segments are kept separate so their dictionary expansions
// never form a Cartesian product during preparation.
struct Compound<'a> {
    leading: &'a str,
    segments: Vec<&'a str>,
    suffix: &'a str,
    extension: &'a str,
}

fn compounds(term: &str) -> Vec<Compound<'_>> {
    if term.len() > filename::MAX_FILENAME_QUERY_CHARACTERS {
        return Vec::new();
    }
    let mut result = Vec::new();
    for (leading, rest) in filename::leading_splits(term) {
        let dot = rest.find('.').unwrap_or(rest.len());
        let (stem, extension) = rest.split_at(dot);
        if filename::split_suffix(extension).is_none() {
            continue;
        }
        let mut segments = Vec::new();
        let mut offset = 0;
        for segment in stem.split('_') {
            if MigemoTerm::parse(segment).is_none() {
                break;
            }
            segments.push(segment);
            offset += segment.len();
            let suffix = &stem[offset..];
            if (!leading.is_empty() || segments.len() > 1)
                && filename::split_suffix(suffix).is_some()
            {
                result.push(Compound {
                    leading,
                    segments: segments.clone(),
                    suffix,
                    extension,
                });
            }
            if suffix.is_empty() {
                break;
            }
            offset += 1;
        }
    }
    result
}

type ReadingIndex = HashMap<char, Vec<(String, bool)>>;

fn index_by_initial(words: impl IntoIterator<Item = (String, bool)>) -> ReadingIndex {
    let mut index = ReadingIndex::new();
    for (word, gap) in words {
        if let Some(initial) = word.chars().next() {
            let initial = filename::fold_width(initial).to_lowercase().next().unwrap();
            index.entry(initial).or_default().push((word, gap));
        }
    }
    index
}

struct CompoundMatcher {
    leading: String,
    segments: Vec<Arc<ReadingIndex>>,
    suffix: String,
}

impl CompoundMatcher {
    fn compile(term: &str, extra: &[&MigemoDictionary]) -> Vec<Self> {
        let mut segment_words = HashMap::new();
        let mut matchers = Vec::new();
        for compound in compounds(term) {
            let mut segments = Vec::new();
            for segment in compound.segments {
                let index = segment_words.entry(segment).or_insert_with(|| {
                    let parsed = MigemoTerm::parse(segment).unwrap();
                    Arc::new(index_by_initial(reading_words(&parsed, extra)))
                });
                segments.push(Arc::clone(index));
            }
            matchers.push(CompoundMatcher {
                leading: compound.leading.to_owned(),
                segments,
                suffix: compound.suffix.to_owned(),
            });
        }
        matchers
    }

    fn visit_ends(
        &self,
        text: &str,
        ignore_case: bool,
        mut visit: impl FnMut(usize, bool) -> bool,
    ) -> bool {
        if !filename::literal_prefix(text, &self.leading, ignore_case) {
            return false;
        }
        let count = self.leading.chars().count();
        let byte = text
            .char_indices()
            .nth(count)
            .map_or(text.len(), |(i, _)| i);
        self.visit_segment(&text[byte..], count, 0, ignore_case, &mut visit)
    }

    fn visit_segment(
        &self,
        text: &str,
        offset: usize,
        index: usize,
        ignore_case: bool,
        visit: &mut impl FnMut(usize, bool) -> bool,
    ) -> bool {
        let Some(initial) = text
            .chars()
            .next()
            .map(|c| filename::fold_width(c).to_lowercase().next().unwrap())
        else {
            return false;
        };
        for (word, gap) in self.segments[index].get(&initial).into_iter().flatten() {
            if !filename::literal_prefix(text, word, ignore_case) {
                continue;
            }
            let length = word.chars().count();
            let byte = text
                .char_indices()
                .nth(length)
                .map_or(text.len(), |(i, _)| i);
            if index + 1 == self.segments.len() {
                if filename::literal_prefix(&text[byte..], &self.suffix, ignore_case)
                    && visit(
                        offset + length + self.suffix.chars().count(),
                        *gap && self.suffix.is_empty(),
                    )
                {
                    return true;
                }
            } else if filename::literal_prefix(&text[byte..], "_", ignore_case) {
                let separator = text[byte..].chars().next().unwrap().len_utf8();
                if self.visit_segment(
                    &text[byte + separator..],
                    offset + length + 1,
                    index + 1,
                    ignore_case,
                    visit,
                ) {
                    return true;
                }
            }
        }
        false
    }
}

// Generate only the reading itself; filename parsing and affixes belong to the
// completion API, while isearch must match text without filename semantics.
pub(crate) fn text_regexp(term: &str) -> Option<String> {
    if term.len() > MAX_TERM_CHARACTERS || !valid_reading(term) {
        return None;
    }
    reading_regexp(term, false).filter(|regexp| regexp.len() <= MAX_REGEXP_BYTES)
}

fn reading_regexp(reading: &str, prune_prefixes: bool) -> Option<String> {
    let mut generator = TernaryRegexGenerator::new();
    let mut alternatives = Vec::new();
    let mut prefix = String::new();
    let mut words = BTreeSet::<String>::new();
    expand_reading(reading, &[], |word| {
        words.insert(word.iter().collect());
    });
    for word in words {
        if prune_prefixes && !prefix.is_empty() && word.starts_with(&prefix) {
            continue;
        }
        prefix.clone_from(&word);
        if word.contains([
            '(', ')', '{', '}', '|', '^', '$', '.', '*', '+', '?', '[', ']', '\\', '-',
        ]) {
            // Emacs escapes a different set of characters from the
            // upstream generator, which also puts hyphens in classes.
            let mut quoted = String::new();
            for character in word.chars() {
                if "$^.*+?[\\]".contains(character) {
                    quoted.push('\\');
                }
                quoted.push(character);
            }
            alternatives.push(quoted);
        } else {
            generator.add(&word.chars().collect::<Vec<_>>());
        }
    }
    let generated = generator.generate(&RegexOperator::EmacsNonNewline);
    if !generated.is_empty() {
        alternatives.push(generated);
    }
    regexp_alternatives(alternatives)
}

pub fn migemo_regexp(term: &str) -> Option<String> {
    migemo_regexp_impl(term, true)
}

fn migemo_regexp_impl(term: &str, include_compounds: bool) -> Option<String> {
    let mut groups = Vec::new();
    if let Some(term) = MigemoTerm::parse(term) {
        for (reading, attached) in term.readings() {
            let Some(expression) =
                reading_regexp(reading, include_compounds && attached.is_empty())
            else {
                continue;
            };
            // Append the shared suffix once instead of repeating it in the
            // expansion of every spelling.
            let mut group = String::new();
            filename::append_literal_regexp(&mut group, term.leading);
            group.push_str(&expression);
            filename::append_literal_regexp(&mut group, attached);
            filename::append_extension_regexp(&mut group, term.extension, attached.is_empty());
            groups.push(group);
        }
    }
    let mut total_bytes: usize = groups.iter().map(String::len).sum();
    let mut segment_regexps = HashMap::new();
    if include_compounds {
        'compound: for compound in compounds(term) {
            let mut group = String::new();
            filename::append_literal_regexp(&mut group, compound.leading);
            for (index, segment) in compound.segments.iter().enumerate() {
                if index > 0 {
                    filename::append_literal_regexp(&mut group, "_");
                }
                let last = index + 1 == compound.segments.len();
                let key = if last {
                    format!("{segment}{}{}", compound.suffix, compound.extension)
                } else {
                    (*segment).to_owned()
                };
                let Some(expression) = segment_regexps
                    .entry(key.clone())
                    .or_insert_with(|| migemo_regexp_impl(&key, false))
                else {
                    continue 'compound;
                };
                group.push_str(expression);
                if total_bytes + group.len() > MAX_REGEXP_BYTES {
                    return None;
                }
            }
            total_bytes += group.len();
            groups.push(group);
        }
    }
    regexp_alternatives(groups).filter(|result| result.len() <= MAX_REGEXP_BYTES)
}

pub struct MigemoMatcher {
    extension: String,
    words: ReadingIndex,
    compounds: Vec<CompoundMatcher>,
}

impl MigemoMatcher {
    pub fn new(term: &str, extra: &[&MigemoDictionary]) -> Option<Self> {
        let parsed = MigemoTerm::parse(term);
        let compounds = CompoundMatcher::compile(term, extra);
        if parsed.is_none() && compounds.is_empty() {
            return None;
        }
        let (literal, extension) = term.split_at(term.find('.').unwrap_or(term.len()));
        // Literal matches take precedence over dictionary spellings for highlighting.
        let gap = parsed.as_ref().is_some_and(|term| term.attached.is_empty());
        let readings = parsed
            .iter()
            .flat_map(|term| expand(term, extra))
            .filter(|(word, _)| word != literal);
        let words = index_by_initial(std::iter::once((literal.to_owned(), gap)).chain(readings));
        Some(Self {
            extension: extension.to_owned(),
            words,
            compounds,
        })
    }

    pub fn has_filename_priority(&self) -> bool {
        !self.extension.is_empty()
    }

    // The highlighter stops at the first span. Ranking also considers later
    // spans, since an early extension may be part of a name like .txt.bak.
    fn visit_stems(
        &self,
        text: &str,
        ignore_case: bool,
        mut visit: impl FnMut(usize, &str, FilenameExtension<'_>) -> bool,
    ) {
        let mut check = |end, gap| {
            let byte = text.char_indices().nth(end).map_or(text.len(), |(i, _)| i);
            visit(
                end,
                &text[byte..],
                FilenameExtension::new(&self.extension, gap),
            )
        };
        let Some(first) = text.chars().next() else {
            return;
        };
        let initial = filename::fold_width(first).to_lowercase().next().unwrap();
        for (word, gap) in self.words.get(&initial).into_iter().flatten() {
            if filename::literal_prefix(text, word, ignore_case)
                && check(word.chars().count(), *gap)
            {
                return;
            }
        }
        for compound in &self.compounds {
            if compound.visit_ends(text, ignore_case, &mut check) {
                return;
            }
        }
    }

    pub fn match_quality(&self, text: &str, ignore_case: bool) -> Option<u8> {
        if !self.has_filename_priority() {
            return self.find(text, 0, ignore_case).map(|_| 0);
        }
        let mut best = None;
        let mut at_component_start = true;
        for (offset, ch) in text.char_indices() {
            self.visit_stems(&text[offset..], ignore_case, |_, tail, extension| {
                best = best.max(extension.match_quality(tail, ignore_case, at_component_start));
                best == Some(filename::MAX_PRIORITY)
            });
            if best == Some(filename::MAX_PRIORITY) {
                break;
            }
            at_component_start = filename::is_component_boundary(ch);
        }
        best.map(|quality| filename::encode_priority(quality, false))
    }

    pub fn find(&self, text: &str, start: usize, ignore_case: bool) -> Option<(usize, usize)> {
        for (begin, (offset, _)) in text.char_indices().enumerate().skip(start) {
            let mut result = None;
            self.visit_stems(&text[offset..], ignore_case, |stem, tail, extension| {
                result = extension
                    .match_end(tail, ignore_case)
                    .map(|length| (begin, begin + stem + length));
                result.is_some()
            });
            if result.is_some() {
                return result;
            }
        }
        None
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn text_regexp_expands_readings_without_filename_affixes() {
        let expression = text_regexp("kensaku").unwrap();
        assert!(expression.contains("検索"));
        assert!(!expression.contains("[^/\\\\\n\r]*?"));
        for unsupported in ["", "kensaku.txt", "2026-kensaku", "kensaku_test"] {
            assert!(text_regexp(unsupported).is_none(), "{unsupported}");
        }
        assert!(text_regexp(&"a".repeat(MAX_TERM_CHARACTERS + 1)).is_none());
        assert!(text_regexp("pa-to").is_some());
    }

    #[test]
    fn filename_prefixes_and_multiple_readings() {
        for (query, text, expected) in [
            ("report-nihon.txt", "😀report-日本.txt", Some((1, 14))),
            (
                "report-final_nihon.txt",
                "report-final_日本.txt",
                Some((0, 19)),
            ),
            ("nihon_kaigi.txt", "日本_会議.txt", Some((0, 9))),
            ("nihon_kaigi.txt", "日本_kaigi.txt", Some((0, 12))),
            ("nihon_report.txt", "日本_report.txt", Some((0, 13))),
            ("nihon_kaigi.txt", "日本/会議.txt", None),
            (
                "report-nihon.txt",
                "ＲＥＰＯＲＴ－日本．ＴＸＴ",
                Some((0, 13)),
            ),
        ] {
            let matcher = MigemoMatcher::new(query, &[]).unwrap();
            assert_eq!(matcher.find(text, 0, true), expected, "{query}: {text}");
            assert!(migemo_regexp(query).is_some(), "{query}");
        }
        let matcher = MigemoMatcher::new("nihon_kaigi.txt", &[]).unwrap();
        assert_eq!(matcher.match_quality("日本_会議.txt", false), Some(6));
        assert_eq!(matcher.match_quality("日本_会議.txt.bak", false), Some(2));
        assert_eq!(matcher.match_quality("日本_会議.pdf", false), None);
        let long_prefix = format!("{}-nihon.txt", "a".repeat(40));
        let long_text = format!("{}-日本.txt", "a".repeat(40));
        assert!(MigemoMatcher::new(&long_prefix, &[])
            .unwrap()
            .find(&long_text, 0, false)
            .is_some());
        assert!(migemo_regexp(&long_prefix).is_some());
        let long_suffix = format!("nihon_{}.txt", "x".repeat(40));
        let long_text = format!("日本_{}.txt", "x".repeat(40));
        assert!(MigemoMatcher::new(&long_suffix, &[])
            .unwrap()
            .find(&long_text, 0, false)
            .is_some());
        let long_hyphen = format!("nihon-{}.txt", "x".repeat(40));
        let long_hyphen_text = format!("日本-{}.txt", "x".repeat(40));
        assert!(MigemoMatcher::new(&long_hyphen, &[])
            .unwrap()
            .find(&long_hyphen_text, 0, false)
            .is_some());
        assert!(migemo_regexp(&long_hyphen).is_some());
        assert!(MigemoMatcher::new(&"a".repeat(33), &[]).is_none());
    }

    #[test]
    fn combined_long_literals_and_readings() {
        let suffix = "x".repeat(40);
        for (query, text) in [
            (
                format!("ko-hi--{suffix}.txt"),
                format!("コーヒー-{suffix}.txt"),
            ),
            (
                format!("report-nihon_{suffix}.txt"),
                format!("report-日本_{suffix}.txt"),
            ),
            (
                format!("nihon_kaigi_{suffix}.txt"),
                format!("日本_会議_{suffix}.txt"),
            ),
        ] {
            let matcher = MigemoMatcher::new(&query, &[]).unwrap();
            assert!(matcher.find(&text, 0, false).is_some(), "{query}");
            assert_eq!(matcher.match_quality(&text, false), Some(6), "{query}");
            assert!(migemo_regexp(&query).is_some(), "{query}");
        }
        let matcher = MigemoMatcher::new("report-nihon_kaigi-report.txt", &[]).unwrap();
        assert!(matcher
            .find("report-日本_会議-report.txt", 0, false)
            .is_some());
        assert_eq!(
            matcher.find("report-日本_会議-report-old.txt", 0, false),
            None
        );
        assert!(migemo_regexp("report-nihon_kaigi-report.txt").is_some());
    }

    #[test]
    fn attached_separators_and_leading_numbers() {
        for (query, text) in [
            ("kaigi-2026", "会議-2026.org"),
            ("nihon_report", "日本_report.txt"),
            ("2026kaigi", "2026会議.org"),
            ("2026-kaigi", "2026-会議.org"),
            ("2026_kaigi", "2026_会議.org"),
            ("pa-2026", "パー2026"),
            ("ko-hi-2026", "コーヒー2026"),
        ] {
            assert!(
                MigemoMatcher::new(query, &[])
                    .unwrap()
                    .find(text, 0, false)
                    .is_some(),
                "{query}"
            );
            assert!(migemo_regexp(query).is_some(), "{query}");
        }
        assert!(MigemoMatcher::new("kaigi-2026", &[])
            .unwrap()
            .find("会議2026", 0, false)
            .is_none());
    }

    #[test]
    fn alphabetic_hyphen_suffixes_stay_literal() {
        for (query, text) in [
            ("nihon-report", "日本-report.txt"),
            ("nihon-report.txt", "日本-report.txt"),
            ("nihon-report-final.txt", "日本-report-final.txt"),
            ("ko-hi--2026", "コーヒー-2026"),
            ("ko-hi-2026", "コーヒー2026"),
            ("pa-to", "パートナー"),
        ] {
            assert!(
                MigemoMatcher::new(query, &[])
                    .unwrap()
                    .find(text, 0, false)
                    .is_some(),
                "{query} {text}"
            );
        }
        assert!(migemo_regexp("nihon-report").is_some());
        let matcher = MigemoMatcher::new("nihon-report.txt", &[]).unwrap();
        assert_eq!(matcher.match_quality("日本-report.txt", false), Some(6));
        assert_eq!(matcher.find("日本-report-old.txt", 0, false), None);
        assert_eq!(matcher.find("nihon-report.txt", 0, false), Some((0, 16)));
        assert!(migemo_regexp("nihon-report.txt")
            .unwrap()
            .contains("[-－][rｒ][eｅ][pｐ][oｏ][rｒ][tｔ][.．][tｔ][xｘ][tｔ]"));
    }

    #[test]
    fn fullwidth_filename_literals_preserve_offsets_and_boundaries() {
        for (query, text, end) in [
            ("nihon-report.txt", "😀日本－report．ｔｘｔ", 14),
            ("kaigi2026.txt", "😀会議２０２６．ｔｘｔ", 11),
            ("2026-kaigi.txt", "😀２０２６－会議．ｔｘｔ", 12),
            ("nihon.txt", "😀ＮＩＨＯＮ．ＴＸＴ", 10),
        ] {
            let matcher = MigemoMatcher::new(query, &[]).unwrap();
            let ignore_case = query == "nihon.txt";
            assert_eq!(
                matcher.find(text, 0, ignore_case),
                Some((1, end)),
                "{query}"
            );
        }
        let matcher = MigemoMatcher::new("nihon.txt", &[]).unwrap();
        assert_eq!(matcher.find("日本/．ｔｘｔ", 0, false), None);
        assert_eq!(matcher.find("日本．ＴＸＴ", 0, false), None);
        assert_eq!(matcher.find("日本．ＴＸＴ", 0, true), Some((0, 6)));
    }

    #[test]
    fn filename_priority_uses_best_matching_span() {
        let matcher = MigemoMatcher::new("nihon.txt", &[]).unwrap();
        assert!(matcher.has_filename_priority());
        for (text, expected) in [
            ("日本.txt", Some(6)),
            ("日本語.txt", Some(4)),
            ("新日本.txt", Some(4)),
            ("日本.txt.bak", Some(2)),
            ("日本語.txt.bak", Some(0)),
            ("日本.pdf", None),
            ("日本語.txt.bak/日本.txt", Some(6)),
            ("日本/語.txt", None),
        ] {
            assert_eq!(matcher.match_quality(text, false), expected, "{text}");
        }
        let compound = MigemoMatcher::new("kaigi2026.org", &[]).unwrap();
        assert!(compound.has_filename_priority());
        assert_eq!(compound.match_quality("会議2026.org", false), Some(6));
        let ordinary = MigemoMatcher::new("nihon", &[]).unwrap();
        assert!(!ordinary.has_filename_priority());
        assert_eq!(ordinary.match_quality("日本", false), Some(0));
        assert_eq!(ordinary.match_quality("英語", false), None);
        let case = MigemoMatcher::new("nihon.TXT", &[]).unwrap();
        assert_eq!(case.match_quality("日本.txt", false), None);
        assert_eq!(case.match_quality("日本.txt", true), Some(6));
        let folded_extension = MigemoMatcher::new("nihon.k", &[]).unwrap();
        assert_eq!(folded_extension.match_quality("日本.K", true), Some(6));
    }

    #[test]
    fn accepts_migemo_long_vowels_and_syllabic_n() {
        for (term, text) in [
            ("pa-to", "パートナー"),
            ("ko-hi-", "コーヒー"),
            ("kan'i", "簡易"),
        ] {
            assert!(MigemoMatcher::new(term, &[])
                .unwrap()
                .find(text, 0, false)
                .is_some());
        }
        for term in ["", "-pa", "a.*", "abc''", "abc'd", "検索"] {
            assert!(MigemoMatcher::new(term, &[]).is_none(), "{term}");
        }
    }

    #[test]
    fn bundled_readings_cover_mixed_spellings_and_the_abbreviation() {
        for (term, text) in [
            ("keiji", "軽自"),
            ("keiji", "軽自動車"),
            ("toiawase", "問い合わせ"),
            ("moushiko", "申し込み"),
        ] {
            assert!(MigemoMatcher::new(term, &[])
                .unwrap()
                .find(text, 0, false)
                .is_some());
        }
    }

    #[test]
    fn filename_suffixes_attach_to_expansions_and_remain_literal() {
        for (term, text, expected) in [
            ("kaigi2026", "会議2026.org", Some((0, 6))),
            ("nihon.txt", "日本.txt", Some((0, 6))),
            ("kaigi2026.org", "会議2026.org", Some((0, 10))),
            ("kaigi2026.org", "会議2026-old.org", None),
            ("kaigi2026", "会議-2026.org", None),
            ("nihon.tar.gz", "日本.tar.gz", Some((0, 9))),
            ("nihon.", "日本.txt", Some((0, 3))),
            ("nihon.txt", "日本Xtxt", None),
        ] {
            assert_eq!(
                MigemoMatcher::new(term, &[]).unwrap().find(text, 0, false),
                expected,
                "{term}"
            );
        }
        let matcher = MigemoMatcher::new("nihon.TXT", &[]).unwrap();
        assert_eq!(matcher.find("日本.txt", 0, false), None);
        assert_eq!(matcher.find("日本.txt", 0, true), Some((0, 6)));
        assert_eq!(matcher.find("NIHON.TXT", 0, false), None);
        assert_eq!(matcher.find("NIHON.TXT", 0, true), Some((0, 9)));
        assert!(migemo_regexp("nihon.txt")
            .unwrap()
            .contains("[.．][tｔ][xｘ][tｔ]"));
        for invalid in ["a.*", "nihon.txt*", "nihon/abc"] {
            assert!(MigemoMatcher::new(invalid, &[]).is_none(), "{invalid}");
            assert!(migemo_regexp(invalid).is_none(), "{invalid}");
        }
        assert!(MigemoMatcher::new(&format!("a.{}", "x".repeat(31)), &[]).is_some());
    }

    #[test]
    fn suffix_follows_a_stem_prefix_without_crossing_path_components() {
        let matcher = MigemoMatcher::new("pa-to.txt", &[]).unwrap();
        for (text, expected) in [
            ("パート.txt", Some((0, 7))),
            ("パートナー.txt", Some((0, 9))),
            ("😀パートナー.txt", Some((1, 10))),
            ("パートナー.pdf", None),
            ("パート/ナー.txt", None),
            ("パート\\ナー.txt", None),
            ("パート\nナー.txt", None),
        ] {
            assert_eq!(matcher.find(text, 0, false), expected, "{text}");
        }
        assert_eq!(
            MigemoMatcher::new("pa-to.tx", &[])
                .unwrap()
                .find("パートナー.txt", 0, false),
            Some((0, 8))
        );
        let regexp = migemo_regexp("pa-to.txt").unwrap();
        assert!(regexp.contains("[^/\\\\\n\r]*?[.．][tｔ][xｘ][tｔ]"));
    }

    #[test]
    fn ascii_starts_include_width_folded_dictionary_words() {
        let bytes = compact_dictionary_builder::build(HashMap::from([(
            "けんさく".to_owned(),
            vec!["Ｚ検索".to_owned()],
        )]));
        let local = MigemoDictionary(CompactDictionary::new(&bytes));
        let matcher = MigemoMatcher::new("kensaku", &[&local]).unwrap();
        assert_eq!(matcher.find("😀abcZ検索", 1, false), Some((4, 7)));
        assert_eq!(matcher.find("😀abcz検索", 1, true), Some((4, 7)));
        // Case-sensitive matching skips the lowercase z but still finds 検索.
        assert_eq!(matcher.find("😀abcz検索", 1, false), Some((5, 7)));
    }

    #[test]
    fn suffix_after_a_short_prefix_preserves_longer_candidates() {
        let bytes = compact_dictionary_builder::build(HashMap::from([(
            "かいぎ".to_owned(),
            vec!["会議".to_owned(), "会議室".to_owned()],
        )]));
        let local = MigemoDictionary(CompactDictionary::new(&bytes));
        let matcher = MigemoMatcher::new("kaigi2026", &[&local]).unwrap();
        assert_eq!(matcher.find("会議室2026", 0, false), Some((0, 7)));
        assert_eq!(matcher.find("会議2026", 0, false), Some((0, 6)));
    }

    #[test]
    fn merges_local_words_without_hiding_bundled_prefixes() {
        let bytes = rustmigemo::migemo::compact_dictionary_builder::build(HashMap::from([
            ("ぱーとふ".to_owned(), vec!["パート譜".to_owned()]),
            ("けんさくげきじょう".to_owned(), vec!["検索劇場".to_owned()]),
            ("くらうど".to_owned(), vec!["新製品（β）".to_owned()]),
        ]));
        let local = MigemoDictionary(CompactDictionary::new(&bytes));
        let part = MigemoMatcher::new("pa-to", &[&local]).unwrap();
        assert_eq!(part.find("パートナー", 0, false), Some((0, 3)));
        assert_eq!(part.find("A PA-TO", 0, true), Some((2, 7)));
        assert_eq!(part.find("A PA-TO", 0, false), None);
        assert_eq!(part.find("ＰＡ－ＴＯ", 0, true), Some((0, 5)));
        assert_eq!(part.find("ＰＡ－ＴＯ", 0, false), None);
        let mixed = MigemoMatcher::new("kuraudo", &[&local]).unwrap();
        assert_eq!(mixed.find("😀新製品（β）", 0, false), Some((1, 7)));
        assert!(migemo_regexp("kensaku").unwrap().contains("検索"));
    }
}
