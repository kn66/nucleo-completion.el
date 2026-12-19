//! Apply filename affixes to direct pinyin and Hangul matches.

use std::collections::HashMap;
use std::sync::Arc;

use crate::filename::{self, FilenameExtension};
use crate::hangul::HangulMatcher;
use crate::languages::{
    self, regexp_alternatives, PinyinInitialsMatcher, PinyinMatcher, MAX_REGEXP_BYTES,
};

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) enum FilenameLanguage {
    Pinyin,
    PinyinInitials,
    Hangul,
}

fn filename_parts<'a>(leading: &str, rest: &'a str) -> Option<(&'a str, &'a str)> {
    let boundary = rest.find(['-', '_', '.']).unwrap_or(rest.len());
    let (word, suffix) = rest.split_at(boundary);
    let (_, extension) = filename::split_suffix(suffix)?;
    let reading = word.trim_end_matches(|c: char| c.is_ascii_digit());
    if reading.is_empty() || (leading.is_empty() && reading == rest) {
        return None;
    }
    Some((&rest[..rest.len() - extension.len()], extension))
}

enum FilenameReading {
    Pinyin(PinyinMatcher),
    PinyinInitials(PinyinInitialsMatcher),
    Hangul(HangulMatcher),
}

type ReadingCache<'a> = HashMap<(&'a str, FilenameLanguage), Option<Arc<FilenameReading>>>;

impl FilenameReading {
    fn new(term: &str, language: FilenameLanguage) -> Option<Self> {
        match language {
            FilenameLanguage::Pinyin => PinyinMatcher::new(term).map(Self::Pinyin),
            FilenameLanguage::PinyinInitials => {
                PinyinInitialsMatcher::new(term).map(Self::PinyinInitials)
            }
            FilenameLanguage::Hangul => HangulMatcher::new(term).map(Self::Hangul),
        }
    }

    fn visit_ends(&self, text: &str, ignore_case: bool, mut visit: impl FnMut(usize)) {
        match self {
            Self::Pinyin(matcher) => matcher.prefix_ends(text).for_each(visit),
            Self::PinyinInitials(matcher) => matcher.prefix_ends(text).for_each(visit),
            Self::Hangul(matcher) => {
                if let Some(length) = matcher.match_prefix(text.chars(), ignore_case) {
                    visit(length);
                }
            }
        }
    }
}

struct Segment {
    // A filename match must begin with a reading. Only subsequent
    // underscore-separated segments can also match their literal text.
    literal: Option<String>,
    readings: Vec<(Arc<FilenameReading>, String)>,
}

struct FilenameAlternative {
    leading: String,
    segments: Vec<Segment>,
}

fn reading_parts(term: &str, language: FilenameLanguage) -> impl Iterator<Item = (&str, &str)> {
    let split = term.find(['-', '_']).unwrap_or(term.len());
    let (word, affix) = term.split_at(split);
    let base = word.trim_end_matches(|c: char| c.is_ascii_digit());
    let toned = (matches!(language, FilenameLanguage::Pinyin) && base.len() != word.len())
        .then_some((word, affix));
    std::iter::once((base, &term[base.len()..])).chain(toned)
}

impl Segment {
    fn compile<'a>(
        term: &'a str,
        language: FilenameLanguage,
        cache: &mut ReadingCache<'a>,
        compound: bool,
    ) -> Self {
        let mut readings = Vec::new();
        // Initials-enabled compounds can mix full readings and initials.
        let full = (compound && language == FilenameLanguage::PinyinInitials)
            .then_some(FilenameLanguage::Pinyin);
        for language in full.into_iter().chain([language]) {
            for (word, suffix) in reading_parts(term, language) {
                let reading = cache
                    .entry((word, language))
                    .or_insert_with(|| FilenameReading::new(word, language).map(Arc::new));
                if let Some(reading) = reading {
                    readings.push((Arc::clone(reading), suffix.to_owned()));
                }
            }
        }
        Self {
            literal: None,
            readings,
        }
    }

    fn visit<'a>(
        &self,
        text: &'a str,
        ignore_case: bool,
        mut visit: impl FnMut(usize, &'a str, bool, bool),
    ) {
        if let Some(literal) = &self.literal {
            if filename::literal_prefix(text, literal, ignore_case) {
                let len = literal.chars().count();
                visit(len, advance(text, len), false, true);
            }
        }
        for (index, (reading, suffix)) in self.readings.iter().enumerate() {
            reading.visit_ends(text, ignore_case, |end| {
                let tail = advance(text, end);
                if filename::literal_prefix(tail, suffix, ignore_case) {
                    let len = suffix.chars().count();
                    visit(end + len, advance(tail, len), suffix.is_empty(), index == 0);
                }
            });
        }
    }
}

fn advance(text: &str, count: usize) -> &str {
    text.char_indices()
        .nth(count)
        .map_or("", |(offset, _)| &text[offset..])
}

fn compound_parts(rest: &str) -> Option<(&str, Vec<&str>, &str)> {
    let (stem, extension) = rest.split_at(rest.find('.').unwrap_or(rest.len()));
    filename::split_suffix(extension)?;
    if stem.chars().any(filename::is_component_boundary) {
        return None;
    }
    let (first, tail) = stem.split_once('_')?;
    let segments: Vec<_> = tail.split('_').collect();
    if segments.iter().any(|segment| segment.is_empty()) {
        return None;
    }
    Some((first, segments, extension))
}

pub(crate) struct LanguageFilenameMatcher {
    extension: String,
    alternatives: Vec<FilenameAlternative>,
    language: FilenameLanguage,
}

impl LanguageFilenameMatcher {
    pub fn new(term: &str, language: FilenameLanguage) -> Option<Self> {
        if term.chars().count() > filename::MAX_FILENAME_QUERY_CHARACTERS {
            return None;
        }
        let mut alternatives = Vec::new();
        // Leading splits share tails. Compile each distinct reading once
        // to avoid a quadratic number of pinyin transition tables.
        let mut cache = HashMap::new();
        for (leading, rest) in filename::leading_splits(term) {
            if let Some((first, pieces, _)) = compound_parts(rest) {
                let first = Segment::compile(first, language, &mut cache, true);
                if !first.readings.is_empty() {
                    let mut segments = vec![first];
                    segments.extend(pieces.into_iter().map(|piece| Segment {
                        literal: Some(piece.to_owned()),
                        ..Segment::compile(piece, language, &mut cache, true)
                    }));
                    alternatives.push(FilenameAlternative {
                        leading: leading.to_owned(),
                        segments,
                    });
                }
            }
            if let Some((stem, _)) = filename_parts(leading, rest) {
                let segment = Segment::compile(stem, language, &mut cache, false);
                if !segment.readings.is_empty() {
                    alternatives.push(FilenameAlternative {
                        leading: leading.to_owned(),
                        segments: vec![segment],
                    });
                }
            }
        }
        if alternatives.is_empty() {
            return None;
        }
        Some(Self {
            extension: term[term.find('.').unwrap_or(term.len())..].to_owned(),
            language,
            alternatives,
        })
    }

    pub fn has_filename_priority(&self) -> bool {
        !self.extension.is_empty()
    }

    // Pinyin can finish at several positions because syllable boundaries are
    // ambiguous. Check the affixes for each possible end of the reading.
    fn visit_stems(
        &self,
        text: &str,
        ignore_case: bool,
        mut visit: impl FnMut(usize, &str, FilenameExtension<'_>, bool),
    ) {
        'alternative: for alternative in &self.alternatives {
            if !filename::literal_prefix(text, &alternative.leading, ignore_case) {
                continue;
            }
            // Query prefixes are ASCII, but candidates can use fullwidth forms.
            let mut length = alternative.leading.len();
            let mut tail = advance(text, length);
            let (last, preceding) = alternative.segments.split_last().unwrap();
            for segment in preceding {
                // All successful readings must end at the same separator.
                let mut next = None;
                segment.visit(tail, ignore_case, |len, rest, _, _| {
                    if let Some(rest) = rest.strip_prefix(['_', '＿']) {
                        next = Some((len + 1, rest));
                    }
                });
                let Some((len, rest)) = next else {
                    continue 'alternative;
                };
                length += len;
                tail = rest;
            }
            // A trailing digit breaks ties only when both a literal number
            // and a pinyin tone are valid interpretations before an extension.
            let tiebreak = self.language == FilenameLanguage::Pinyin
                && !self.extension.is_empty()
                && last.readings.len() == 2;
            last.visit(tail, ignore_case, |len, rest, allow_gap, literal| {
                visit(
                    length + len,
                    rest,
                    FilenameExtension::new(&self.extension, allow_gap),
                    tiebreak && literal,
                );
            });
        }
    }

    pub fn find(&self, text: &str, start: usize, ignore_case: bool) -> Option<(usize, usize)> {
        for (begin, (offset, _)) in text.char_indices().enumerate().skip(start) {
            let mut length = None;
            self.visit_stems(&text[offset..], ignore_case, |stem, tail, extension, _| {
                if let Some(suffix) = extension.match_end(tail, ignore_case) {
                    length = length.max(Some(stem + suffix));
                }
            });
            if let Some(length) = length {
                return Some((begin, begin + length));
            }
        }
        None
    }

    pub fn match_quality(&self, text: &str, ignore_case: bool) -> Option<u8> {
        let mut at_component_start = true;
        let mut best = None;
        for (offset, character) in text.char_indices() {
            self.visit_stems(
                &text[offset..],
                ignore_case,
                |_, tail, extension, literal_number| {
                    let quality = extension
                        .match_quality(tail, ignore_case, at_component_start)
                        .map(|quality| filename::encode_priority(quality, literal_number));
                    best = best.max(quality);
                },
            );
            at_component_start = filename::is_component_boundary(character);
        }
        best
    }
}

pub(crate) fn regexp(term: &str, language: FilenameLanguage) -> Option<String> {
    let reading_regexp = match language {
        FilenameLanguage::Pinyin => languages::pinyin_regexp,
        FilenameLanguage::PinyinInitials => return None,
        FilenameLanguage::Hangul => languages::hangul_regexp,
    };
    if term.chars().count() > filename::MAX_FILENAME_QUERY_CHARACTERS {
        return None;
    }
    let mut expressions = Vec::new();
    let mut parsed = false;
    let mut total_bytes = 0;
    for (leading, rest) in filename::leading_splits(term) {
        let Some((stem, extension)) = filename_parts(leading, rest) else {
            continue;
        };
        parsed = true;
        for (reading, attached) in reading_parts(stem, language) {
            if let Some(reading) = reading_regexp(reading) {
                let mut expression = String::new();
                filename::append_literal_regexp(&mut expression, leading);
                expression.push_str(&reading);
                filename::append_literal_regexp(&mut expression, attached);
                filename::append_extension_regexp(&mut expression, extension, attached.is_empty());
                total_bytes += expression.len();
                if total_bytes > MAX_REGEXP_BYTES {
                    return None;
                }
                expressions.push(expression);
            }
        }
    }
    // Compose segment alternatives independently, keeping the expression
    // linear while preserving literal numbers and pinyin tone interpretations.
    let segment_regexp = |segment: &str, extension: &str| {
        let mut expressions = Vec::new();
        for (reading, suffix) in reading_parts(segment, language) {
            if let Some(mut expression) = reading_regexp(reading) {
                filename::append_literal_regexp(&mut expression, suffix);
                filename::append_extension_regexp(&mut expression, extension, suffix.is_empty());
                expressions.push(expression);
            }
        }
        regexp_alternatives(expressions)
    };
    for (leading, rest) in filename::leading_splits(term) {
        let Some((first, segments, extension)) = compound_parts(rest) else {
            continue;
        };
        let Some(first) = segment_regexp(first, "") else {
            continue;
        };
        let mut expression = String::new();
        filename::append_literal_regexp(&mut expression, leading);
        expression.push_str(&first);
        for (index, segment) in segments.iter().enumerate() {
            filename::append_literal_regexp(&mut expression, "_");
            let mut literal = String::new();
            filename::append_literal_regexp(&mut literal, segment);
            let extension = if index + 1 == segments.len() {
                extension
            } else {
                ""
            };
            filename::append_extension_regexp(&mut literal, extension, false);
            if let Some(reading) = segment_regexp(segment, extension) {
                expression.push_str("\\(?:");
                expression.push_str(&literal);
                expression.push_str("\\|");
                expression.push_str(&reading);
                expression.push_str("\\)");
            } else {
                expression.push_str(&literal);
            }
        }
        total_bytes += expression.len();
        if total_bytes > MAX_REGEXP_BYTES {
            return None;
        }
        expressions.push(expression);
        parsed = true;
    }
    if !parsed {
        return reading_regexp(term);
    }
    regexp_alternatives(expressions).filter(|expression| expression.len() <= MAX_REGEXP_BYTES)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn compounds_match_readings_and_literal_segments() {
        let chinese =
            LanguageFilenameMatcher::new("zhongguo_huiyi.txt", FilenameLanguage::Pinyin).unwrap();
        assert_eq!(
            chinese.find("😀中国＿会议．ｔｘｔ", 0, false),
            Some((1, 10))
        );
        assert!(chinese.match_quality("中国_huiyi.txt", false).is_some());
        assert!(chinese.match_quality("中国/会议.txt", false).is_none());
        assert!(LanguageFilenameMatcher::new(
            "report-zhongguo_huiyi.txt",
            FilenameLanguage::Pinyin
        )
        .unwrap()
        .match_quality("report-中国_会议.txt", false)
        .is_some());
        let korean =
            LanguageFilenameMatcher::new("ㄱㅅ_ㅎㅇ.txt", FilenameLanguage::Hangul).unwrap();
        assert!(korean.match_quality("감사_회의.txt", false).is_some());
        assert!(regexp("zhongguo_huiyi.txt", FilenameLanguage::Pinyin).is_some());
        assert!(regexp("ㄱㅅ_ㅎㅇ.txt", FilenameLanguage::Hangul).is_some());
    }

    #[test]
    fn repeated_readings_keep_literal_and_fullwidth_segments() {
        let matcher = LanguageFilenameMatcher::new(
            "zhongguo_zhongguo_zhongguo.txt",
            FilenameLanguage::Pinyin,
        )
        .unwrap();
        assert_eq!(
            matcher.find("😀中国＿zhongguo_中国.txt", 0, false),
            Some((1, 19))
        );
        assert_eq!(matcher.find("中国/zhongguo_中国.txt", 0, false), None);
    }

    #[test]
    fn literal_number_breaks_only_equal_filename_quality() {
        let matcher =
            LanguageFilenameMatcher::new("zhongguo2.txt", FilenameLanguage::Pinyin).unwrap();
        let literal = matcher.match_quality("中国2.txt", false).unwrap();
        let tonal = matcher.match_quality("中国.txt", false).unwrap();
        assert!(literal > tonal);
        assert!(matcher.match_quality("dir/中国2.txt", false).unwrap() > tonal);
        assert!(matcher.match_quality("prefix中国2.txt", false).unwrap() < tonal);
        assert_eq!(matcher.find("中国2.txt", 0, false), Some((0, 7)));
        assert_eq!(matcher.find("中国.txt", 0, false), Some((0, 6)));
        let compound =
            LanguageFilenameMatcher::new("zhongguo_ma1.txt", FilenameLanguage::Pinyin).unwrap();
        assert!(
            compound.match_quality("中国_马1.txt", false).unwrap()
                > compound.match_quality("中国_妈.txt", false).unwrap()
        );
        let without_extension =
            LanguageFilenameMatcher::new("zhongguo2", FilenameLanguage::Pinyin).unwrap();
        assert_eq!(
            without_extension.match_quality("中国2", false),
            without_extension.match_quality("中国", false)
        );
        let dated =
            LanguageFilenameMatcher::new("zhong1guo2-2026.txt", FilenameLanguage::Pinyin).unwrap();
        assert!(dated.match_quality("中国-2026.txt", false).is_some());
    }

    #[test]
    fn fullwidth_literal_affixes_keep_character_offsets() {
        let matcher =
            LanguageFilenameMatcher::new("2026-zhongguo2.txt", FilenameLanguage::Pinyin).unwrap();
        assert_eq!(
            matcher.find("😀２０２６－中国２．ｔｘｔ", 0, false),
            Some((1, 13))
        );
        assert!(matcher
            .match_quality("２０２６－中国２．ｔｘｔ", false)
            .is_some());
        let expression = regexp("2026-zhongguo2.txt", FilenameLanguage::Pinyin).unwrap();
        assert!(expression.contains('２'));
        assert!(expression.contains('－'));
    }
    #[test]
    fn ascii_prefixes_match_original_character_offsets() {
        let chinese =
            LanguageFilenameMatcher::new("report-zhongguo.txt", FilenameLanguage::Pinyin).unwrap();
        assert_eq!(chinese.find("😀report-中国.txt", 0, false), Some((1, 14)));
        assert!(chinese.match_quality("report-中国.txt", false).is_some());
        let korean =
            LanguageFilenameMatcher::new("report-감사.txt", FilenameLanguage::Hangul).unwrap();
        assert_eq!(korean.find("😀report-감사.txt", 0, false), Some((1, 17)));
        assert!(korean.match_quality("report-감사.txt", false).is_some());
        assert!(regexp("report-zhongguo.txt", FilenameLanguage::Pinyin)
            .unwrap()
            .contains("[rｒ]"));
        assert!(regexp("report-감사.txt", FilenameLanguage::Hangul)
            .unwrap()
            .contains("[rｒ]"));
    }

    #[test]
    fn long_literal_affixes_do_not_limit_reading() {
        let prefix = "report".repeat(8);
        let query = format!("{prefix}-zhongguo-{}.txt", "a".repeat(40));
        let candidate = format!("{prefix}-中国-{}.txt", "a".repeat(40));
        let matcher = LanguageFilenameMatcher::new(&query, FilenameLanguage::Pinyin).unwrap();
        assert_eq!(
            matcher.find(&candidate, 0, false),
            Some((0, candidate.chars().count()))
        );
        assert!(regexp(&query, FilenameLanguage::Pinyin).is_some());
        let query = format!("{prefix}-감사.txt");
        let candidate = format!("{prefix}-감사.txt");
        assert!(
            LanguageFilenameMatcher::new(&query, FilenameLanguage::Hangul)
                .unwrap()
                .find(&candidate, 0, false)
                .is_some()
        );
        assert!(regexp(&query, FilenameLanguage::Hangul).is_some());
    }
}
