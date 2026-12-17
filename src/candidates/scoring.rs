//! Scan Emacs candidates and rank fuzzy matches, retaining regexp-only hits.

use std::cmp::{Ordering, Reverse};
use std::collections::HashMap;

use emacs::{defun, Env, IntoLisp, Result, Value, Vector};
use nucleo_matcher::pattern::Pattern;
use nucleo_matcher::Utf32Str;

use super::interrupt_after_processed;
use crate::matcher::with_matcher;
use crate::regexp::RegexpGroups;

pub(super) struct CandidateScan<'e, T> {
    pub(super) matches: Vec<T>,
    pub(super) regexp_only: Vec<RegexpOnlyCandidate<'e>>,
}

pub(super) struct RegexpOnlyCandidate<'e> {
    pub(super) value: Value<'e>,
    pub(super) non_ascii: bool,
    match_priority: u8,
}

fn order_regexp_only_matches(candidates: &mut [RegexpOnlyCandidate<'_>]) {
    if candidates
        .iter()
        .any(|candidate| candidate.match_priority > 0)
    {
        candidates.sort_by_key(|candidate| Reverse(candidate.match_priority));
    }
}

pub(super) struct ScoredCandidate<'e> {
    index: usize,
    value: Value<'e>,
    score: u32,
}

pub(super) struct ScoredCandidateWithTies<'e> {
    value: Value<'e>,
    sort_data: CandidateSortData,
}

pub(super) trait ScoredCandidateEntry<'e> {
    fn value(&self) -> Value<'e>;
    fn score(&self) -> u32;
}

impl<'e> ScoredCandidateEntry<'e> for ScoredCandidate<'e> {
    fn value(&self) -> Value<'e> {
        self.value
    }

    fn score(&self) -> u32 {
        self.score
    }
}

impl<'e> ScoredCandidateEntry<'e> for ScoredCandidateWithTies<'e> {
    fn value(&self) -> Value<'e> {
        self.value
    }

    fn score(&self) -> u32 {
        self.sort_data.score
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
struct CandidateSortData {
    index: usize,
    score: u32,
    history_rank: Option<usize>,
    length: Option<usize>,
    alphabetical_key: Option<String>,
}

#[derive(Clone, Copy)]
pub(super) struct SortOptions {
    pub(super) ties_by_length: bool,
    pub(super) ties_alphabetically: bool,
    ignore_case: bool,
}

impl SortOptions {
    pub(super) fn from_lisp<'e>(
        sort_ties_by_length: Value<'e>,
        sort_ties_alphabetically: Value<'e>,
        ignore_case: bool,
    ) -> Self {
        Self {
            ties_by_length: sort_ties_by_length.is_not_nil(),
            ties_alphabetically: sort_ties_alphabetically.is_not_nil(),
            ignore_case,
        }
    }
}

pub(super) fn collect_history_ranks<'e>(history_ranks: Value<'e>) -> Result<Vec<Option<usize>>> {
    let mut ranks = Vec::new();
    let mut list = history_ranks;

    while list.is_not_nil() {
        let value: Value<'e> = list.car()?;
        ranks.push(if value.is_not_nil() {
            Some(value.into_rust()?)
        } else {
            None
        });
        list = list.cdr()?;
    }

    Ok(ranks)
}

pub(super) enum HistoryRanks<'a> {
    ByIndex(&'a [Option<usize>]),
    ByText(&'a HashMap<String, usize>),
}

impl HistoryRanks<'_> {
    fn lookup(&self, index: usize, text: &str) -> Option<usize> {
        match self {
            Self::ByIndex(ranks) => ranks.get(index).copied().flatten(),
            Self::ByText(ranks) => ranks.get(text).copied(),
        }
    }
}

pub(super) fn collect_history_entries<'e>(
    env: &Env,
    mut list: Value<'e>,
) -> Result<Option<HashMap<String, usize>>> {
    let mut ranks = HashMap::new();
    let mut count = 0;
    while list.is_not_nil() {
        let entry: Value<'e> = list.car()?;
        let key: String = entry.car::<Value>()?.into_rust()?;
        let rank: usize = entry.cdr::<Value>()?.into_rust()?;
        ranks.entry(key).or_insert(rank);
        list = list.cdr()?;
        count += 1;
        if interrupt_after_processed(env, count)? {
            return Ok(None);
        }
    }
    Ok(Some(ranks))
}

// Only owned text crosses module invocations.  Lisp keeps the corresponding
// frozen strings for equality checks and supplies fresh values on each call.
struct CandidateText {
    bytes: std::ops::Range<usize>,
    // ASCII borrows the UTF-8 bytes directly.  Regexp and history matching
    // still need the original UTF-8 text for non-ASCII entries.
    unicode: Option<Box<[char]>>,
}

// Store UTF-8 in one allocation instead of allocating a String for every row.
// Byte ranges stay valid when the backing string grows.
struct CandidateCache {
    text: String,
    entries: Vec<CandidateText>,
}

impl CandidateCache {
    fn push(&mut self, text: &str) {
        let start = self.text.len();
        self.text.push_str(text);
        let unicode = if text.is_ascii() {
            None
        } else {
            // File names often end in an ASCII path or extension. Keep the
            // first printable ASCII character in the grapheme scan (it can
            // join a preceding Prepend character). The remaining printable
            // ASCII characters each start their own grapheme.
            let bytes = text.as_bytes();
            let mut split = bytes.len();
            while split > 1
                && matches!(bytes[split - 1], b' '..=b'~')
                && matches!(bytes[split - 2], b' '..=b'~')
            {
                split -= 1;
            }
            let (prefix, suffix) = text.split_at(split);
            let mut chars = Vec::new();
            match Utf32Str::new(prefix, &mut chars) {
                Utf32Str::Ascii(_) => None,
                Utf32Str::Unicode(_) => {
                    chars.extend(suffix.chars());
                    Some(chars.into_boxed_slice())
                }
            }
        };
        self.entries.push(CandidateText {
            bytes: start..self.text.len(),
            unicode,
        });
    }

    fn row(&self, index: usize) -> (&str, Utf32Str<'_>) {
        let entry = &self.entries[index];
        let text = &self.text[entry.bytes.clone()];
        let utf32 = match &entry.unicode {
            Some(chars) => Utf32Str::Unicode(chars),
            None => Utf32Str::Ascii(text.as_bytes()),
        };
        (text, utf32)
    }
}

impl emacs::Transfer for CandidateCache {}

// Read the frozen text, not the live display string.  The snapshot must
// describe the bytes used for scoring even if a caller edits a string.
struct CacheBuilder<'e> {
    strings: Vector<'e>,
    cache: CandidateCache,
    buffer: Vec<u8>,
}

impl<'e> CacheBuilder<'e> {
    fn new(strings: Vector<'e>, longest: usize) -> Self {
        // Bound scratch space even for direct calls from Lisp.
        let longest = longest.min(8 * 1024 * 1024);
        Self {
            strings,
            cache: CandidateCache {
                text: String::with_capacity(
                    strings.len().saturating_mul(longest).min(8 * 1024 * 1024),
                ),
                entries: Vec::with_capacity(strings.len()),
            },
            buffer: vec![0; longest + 1],
        }
    }

    fn append(&mut self, index: usize) -> Result<()> {
        if self.buffer.len() == 1 {
            let text: String = self.strings.get(index)?;
            self.cache.push(&text);
        } else {
            let value: Value = self.strings.get(index)?;
            let copied = value.copy_string_contents(&mut self.buffer)?;
            // Match emacs-rs FromLisp<String>, which removes trailing zeros.
            self.cache
                .push(std::str::from_utf8(copied)?.trim_end_matches('\0'));
        }
        Ok(())
    }

    fn finish(self, env: &'e Env) -> Result<Value<'e>> {
        Box::new(self.cache).into_lisp(env)
    }
}

/// Legacy callers do not supply the byte budget.
#[defun]
fn prepare_candidates<'e>(env: &'e Env, strings: Vector<'e>) -> Result<Value<'e>> {
    prepare_candidates_sized(env, strings, 0)
}

/// Reuse one buffer to avoid querying the size of every Lisp string.
/// The caller already counted their bytes when enforcing the snapshot limit.
#[defun]
fn prepare_candidates_sized<'e>(
    env: &'e Env,
    strings: Vector<'e>,
    bytes: usize,
) -> Result<Value<'e>> {
    let mut builder = CacheBuilder::new(strings, bytes);
    for index in 0..strings.len() {
        if interrupt_after_processed(env, index)? {
            return env.intern("nil");
        }
        builder.append(index)?;
    }
    builder.finish(env)
}

enum CandidateSource<'e> {
    Live,
    Cached(&'e CandidateCache),
    // [FROZEN-STRINGS LONGEST OUTPUT] is private to a single module call.
    Building {
        request: Vector<'e>,
        builder: CacheBuilder<'e>,
    },
}

pub(super) struct Candidates<'e> {
    values: Vector<'e>,
    source: CandidateSource<'e>,
}

pub(super) fn candidate_vector<'e>(env: &'e Env, candidates: Value<'e>) -> Result<Candidates<'e>> {
    let first = env.call("car-safe", (candidates,))?;
    let kind = env.type_of(first)?;
    if kind == env.intern("user-ptr")? {
        let cache: &CandidateCache = first.into_rust()?;
        let values: Vector = candidates.cdr()?;
        let source = if values.len() == cache.entries.len() {
            CandidateSource::Cached(cache)
        } else {
            CandidateSource::Live
        };
        return Ok(Candidates { values, source });
    }
    if kind == env.intern("vector")? {
        let request: Vector = first.into_rust()?;
        let values: Vector = candidates.cdr()?;
        let strings: Vector = request.get(0)?;
        let source = if strings.len() == values.len() {
            CandidateSource::Building {
                request,
                builder: CacheBuilder::new(strings, request.get(1)?),
            }
        } else {
            CandidateSource::Live
        };
        return Ok(Candidates { values, source });
    }
    // Ordinary lists use vconcat to avoid two Lisp calls per candidate.
    Ok(Candidates {
        values: env.call("vconcat", (candidates,))?.into_rust()?,
        source: CandidateSource::Live,
    })
}

fn scan_candidates<'e, T>(
    env: &Env,
    pattern: &Pattern,
    candidates: Candidates<'e>,
    regexp_groups: Option<&RegexpGroups>,
    mut ranked: impl FnMut(Value<'e>, usize, u32, &str) -> T,
) -> Result<Option<CandidateScan<'e, T>>> {
    with_matcher(|matcher| {
        let mut matches = Vec::new();
        let mut regexp_only = Vec::new();
        let mut regexp_scan = regexp_groups.map(|groups| (groups, groups.scratch()));
        let mut scratch = Vec::new();
        let mut source = candidates.source;
        for index in 0..candidates.values.len() {
            let owned: String;
            let (text, utf32, original) = match &mut source {
                CandidateSource::Cached(cache) => {
                    let (text, utf32) = cache.row(index);
                    (text, utf32, None)
                }
                CandidateSource::Building { builder, .. } => {
                    builder.append(index)?;
                    let (text, utf32) = builder.cache.row(index);
                    (text, utf32, None)
                }
                CandidateSource::Live => {
                    let value: Value = candidates.values.get(index)?;
                    owned = value.into_rust()?;
                    (
                        owned.as_str(),
                        Utf32Str::new(&owned, &mut scratch),
                        Some(value),
                    )
                }
            };
            // Both cache paths only need Emacs values for matching rows.  Always
            // return this call's strings, including their current properties.
            let value = || original.map_or_else(|| candidates.values.get(index), Ok);
            if let Some(score) = pattern.score(utf32, matcher) {
                matches.push(ranked(value()?, index, score, text));
            } else if let Some(match_priority) = regexp_scan
                .as_mut()
                .and_then(|(groups, scratch)| groups.match_quality(text, utf32, matcher, scratch))
            {
                regexp_only.push(RegexpOnlyCandidate {
                    value: value()?,
                    non_ascii: !text.is_ascii(),
                    match_priority,
                });
            }
            if interrupt_after_processed(env, index + 1)? {
                return Ok(None);
            }
        }
        if let CandidateSource::Building { request, builder } = source {
            // Lisp publishes the snapshot only after the complete bundle succeeds.
            request.set(2, builder.finish(request.value().env)?)?;
        }
        order_regexp_only_matches(&mut regexp_only);
        Ok(Some(CandidateScan {
            matches,
            regexp_only,
        }))
    })
}

pub(super) fn score_lisp_candidates<'e>(
    env: &Env,
    pattern: &Pattern,
    candidates: Candidates<'e>,
    regexp_groups: Option<&RegexpGroups>,
) -> Result<Option<CandidateScan<'e, ScoredCandidate<'e>>>> {
    scan_candidates(
        env,
        pattern,
        candidates,
        regexp_groups,
        |value, index, score, _| ScoredCandidate {
            index,
            value,
            score,
        },
    )
}

pub(super) fn sort_scored_candidates<'e>(
    mut matches: Vec<ScoredCandidate<'e>>,
) -> Vec<ScoredCandidate<'e>> {
    matches.sort_unstable_by(compare_scored_candidates);
    matches
}

fn compare_scored_candidates(a: &ScoredCandidate, b: &ScoredCandidate) -> Ordering {
    b.score.cmp(&a.score).then_with(|| a.index.cmp(&b.index))
}

pub(super) fn score_lisp_candidates_with_ties<'e>(
    env: &Env,
    pattern: &Pattern,
    candidates: Candidates<'e>,
    sort_options: SortOptions,
    history_ranks: Option<&HistoryRanks>,
    regexp_groups: Option<&RegexpGroups>,
) -> Result<Option<CandidateScan<'e, ScoredCandidateWithTies<'e>>>> {
    scan_candidates(
        env,
        pattern,
        candidates,
        regexp_groups,
        |value, index, score, text| ScoredCandidateWithTies {
            value,
            sort_data: CandidateSortData {
                index,
                score,
                history_rank: history_ranks.and_then(|ranks| ranks.lookup(index, text)),
                length: sort_options.ties_by_length.then(|| text.chars().count()),
                alphabetical_key: candidate_alphabetical_key(text, sort_options),
            },
        },
    )
}

fn candidate_alphabetical_key(text: &str, sort_options: SortOptions) -> Option<String> {
    if !sort_options.ties_alphabetically {
        return None;
    }

    Some(if sort_options.ignore_case {
        text.to_lowercase()
    } else {
        text.to_owned()
    })
}

pub(super) fn sort_scored_candidates_with_ties<'e>(
    mut matches: Vec<ScoredCandidateWithTies<'e>>,
) -> Vec<ScoredCandidateWithTies<'e>> {
    matches.sort_unstable_by(|a, b| compare_candidate_sort_data(&a.sort_data, &b.sort_data));
    matches
}

fn compare_candidate_sort_data(a: &CandidateSortData, b: &CandidateSortData) -> Ordering {
    b.score
        .cmp(&a.score)
        .then_with(|| compare_candidate_history_tie(a, b))
        .then_with(|| compare_candidate_length_tie(a, b))
        .then_with(|| compare_candidate_alphabetical_tie(a, b))
        .then_with(|| a.index.cmp(&b.index))
}

fn compare_candidate_history_tie(a: &CandidateSortData, b: &CandidateSortData) -> Ordering {
    match (a.history_rank, b.history_rank) {
        (Some(rank_a), Some(rank_b)) => rank_a.cmp(&rank_b),
        (Some(_), None) => Ordering::Less,
        (None, Some(_)) => Ordering::Greater,
        (None, None) => Ordering::Equal,
    }
}

fn compare_candidate_alphabetical_tie(a: &CandidateSortData, b: &CandidateSortData) -> Ordering {
    match (&a.alphabetical_key, &b.alphabetical_key) {
        (Some(key_a), Some(key_b)) => key_a.cmp(key_b),
        _ => Ordering::Equal,
    }
}

fn compare_candidate_length_tie(a: &CandidateSortData, b: &CandidateSortData) -> Ordering {
    match (a.length, b.length) {
        (Some(length_a), Some(length_b)) => length_a.cmp(&length_b),
        _ => Ordering::Equal,
    }
}

pub(super) fn needs_candidate_tie_data(
    sort_options: SortOptions,
    history_ranks: Option<&[Option<usize>]>,
) -> bool {
    history_ranks.is_some() || sort_options.ties_by_length || sort_options.ties_alphabetically
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn cached_text_preserves_matcher_representation() {
        let rows = [
            "",
            "file.txt",
            "検索結果",
            "café",
            "e\u{301}",
            "👩‍💻.txt",
            "e\u{301}.txt",
            "検\r\nfile",
            "検索-00000.txt",
            "漢\u{600}abc",
            "abc検索a",
            "abc検索a b~",
            "検索abc\tdef",
            "a\0b",
            "",
            "last",
        ];
        let mut cache = CandidateCache {
            text: String::new(),
            entries: Vec::new(),
        };
        for text in rows {
            cache.push(text);
        }
        for (index, text) in rows.iter().enumerate() {
            let (cached, utf32) = cache.row(index);
            assert_eq!(cached, *text);
            assert_eq!(utf32, Utf32Str::new(text, &mut Vec::new()));
        }
    }

    fn sort_data(
        index: usize,
        score: u32,
        history_rank: Option<usize>,
        length: Option<usize>,
        alphabetical_key: Option<&str>,
    ) -> CandidateSortData {
        CandidateSortData {
            index,
            score,
            history_rank,
            length,
            alphabetical_key: alphabetical_key.map(ToOwned::to_owned),
        }
    }

    fn sorted_indices(mut items: Vec<CandidateSortData>) -> Vec<usize> {
        items.sort_unstable_by(compare_candidate_sort_data);
        items.into_iter().map(|item| item.index).collect()
    }

    #[test]
    fn history_lookup_uses_exact_candidate_text_or_legacy_index() {
        let ranks = HashMap::from([("Alpha".to_owned(), 2), ("beta".to_owned(), 0)]);
        let by_text = HistoryRanks::ByText(&ranks);
        assert_eq!(by_text.lookup(99, "Alpha"), Some(2));
        assert_eq!(by_text.lookup(0, "alpha"), None);
        let legacy = [None, Some(3)];
        let by_index = HistoryRanks::ByIndex(&legacy);
        assert_eq!(by_index.lookup(1, "anything"), Some(3));
        assert_eq!(by_index.lookup(2, "anything"), None);
    }

    #[test]
    fn candidate_sort_data_can_break_ties_by_length() {
        assert_eq!(
            sorted_indices(vec![
                sort_data(0, 10, None, Some(8), None),
                sort_data(1, 10, None, Some(5), None),
                sort_data(2, 11, None, Some(6), None),
            ]),
            vec![2, 1, 0]
        );
    }

    #[test]
    fn candidate_sort_data_can_break_ties_alphabetically() {
        assert_eq!(
            sorted_indices(vec![
                sort_data(0, 10, None, None, Some("beta")),
                sort_data(1, 10, None, None, Some("alpha")),
                sort_data(2, 9, None, None, Some("aardvark")),
            ]),
            vec![1, 0, 2]
        );
    }

    #[test]
    fn candidate_sort_data_applies_length_before_alphabetical() {
        assert_eq!(
            sorted_indices(vec![
                sort_data(0, 10, None, Some(3), Some("bbb")),
                sort_data(1, 10, None, Some(2), Some("aa")),
                sort_data(2, 10, None, Some(3), Some("ccc")),
                sort_data(3, 10, None, Some(3), Some("aaa")),
            ]),
            vec![1, 3, 0, 2]
        );
    }

    #[test]
    fn candidate_sort_data_applies_history_before_length_and_alphabetical() {
        assert_eq!(
            sorted_indices(vec![
                sort_data(0, 10, Some(1), Some(3), Some("bbb")),
                sort_data(1, 10, None, Some(2), Some("aa")),
                sort_data(2, 9, Some(0), Some(3), Some("ccc")),
                sort_data(3, 10, Some(0), Some(3), Some("aaa")),
            ]),
            vec![3, 0, 1, 2]
        );
    }

    #[test]
    fn candidate_sort_data_treats_missing_history_ranks_as_unranked() {
        assert_eq!(
            sorted_indices(vec![
                sort_data(0, 10, Some(1), None, None),
                sort_data(1, 10, Some(0), None, None),
                sort_data(2, 10, None, None, None),
            ]),
            vec![1, 0, 2]
        );
    }

    #[test]
    fn candidate_alphabetical_key_honors_ignore_case() {
        assert_eq!(
            candidate_alphabetical_key(
                "Beta",
                SortOptions {
                    ties_by_length: false,
                    ties_alphabetically: true,
                    ignore_case: true,
                },
            ),
            Some("beta".to_owned())
        );
        assert_eq!(
            candidate_alphabetical_key(
                "Beta",
                SortOptions {
                    ties_by_length: false,
                    ties_alphabetically: true,
                    ignore_case: false,
                },
            ),
            Some("Beta".to_owned())
        );
        assert_eq!(
            candidate_alphabetical_key(
                "Beta",
                SortOptions {
                    ties_by_length: false,
                    ties_alphabetically: false,
                    ignore_case: true,
                },
            ),
            None
        );
    }
}
