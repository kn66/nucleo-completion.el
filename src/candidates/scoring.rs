//! Scan Emacs candidates and rank fuzzy matches, retaining regexp-only hits.

use std::cmp::Reverse;

use emacs::{Env, IntoLisp, Result, Value, Vector};
use nucleo_matcher::pattern::Pattern;
use nucleo_matcher::{Matcher, Utf32Str};

use super::{input_pending, interrupt_after_processed};
use crate::regexp::RegexpGroups;
use crate::EmacsString;

pub(super) struct CandidateScan<'e> {
    pub(super) matches: Vec<ScoredCandidate<Value<'e>>>,
    pub(super) regexp_only: Vec<RegexpOnlyCandidate<'e>>,
}

pub(super) struct RegexpOnlyCandidate<'e> {
    pub(super) value: Value<'e>,
    pub(super) non_ascii: bool,
    match_priority: u8,
}

pub(super) struct ScoredCandidate<T> {
    pub(super) value: T,
    pub(super) score: u32,
    history_rank: Option<usize>,
    length: Option<usize>,
    alphabetical_key: Option<String>,
}

#[derive(Clone, Copy)]
pub(super) struct SortOptions {
    pub(super) ties_by_length: bool,
    pub(super) ties_alphabetically: bool,
    pub(super) ignore_case: bool,
}

// Emacs values belong to one call. Cache only the frozen text and apply
// the same grapheme conversion to live and cached rows during scoring.
struct CandidateCache {
    rows: Vec<String>,
}

impl emacs::Transfer for CandidateCache {}

enum CandidateSource<'e> {
    Live,
    Cached(&'e CandidateCache),
    // [FROZEN-STRINGS OUTPUT] is private to a single module call.
    Building {
        request: Vector<'e>,
        strings: Vector<'e>,
        rows: Vec<String>,
    },
}

fn candidate_vector<'e>(
    env: &'e Env,
    candidates: Value<'e>,
) -> Result<(Vector<'e>, CandidateSource<'e>)> {
    let first = env.call("car-safe", (candidates,))?;
    let kind = env.type_of(first)?;
    if kind == env.intern("user-ptr")? {
        let cache: &CandidateCache = first.into_rust()?;
        let values: Vector = candidates.cdr()?;
        if values.len() != cache.rows.len() {
            return Ok((values, CandidateSource::Live));
        }
        return Ok((values, CandidateSource::Cached(cache)));
    }
    if kind == env.intern("vector")? {
        let request: Vector = first.into_rust()?;
        let values: Vector = candidates.cdr()?;
        let strings: Vector = request.get(0)?;
        if strings.len() != values.len() {
            return Ok((values, CandidateSource::Live));
        }
        let rows = Vec::with_capacity(strings.len());
        return Ok((
            values,
            CandidateSource::Building {
                request,
                strings,
                rows,
            },
        ));
    }
    // Ordinary lists use vconcat to avoid two Lisp calls per candidate.
    Ok((
        env.call("vconcat", (candidates,))?.into_rust()?,
        CandidateSource::Live,
    ))
}

pub(super) fn rank_candidates<'e>(
    env: &'e Env,
    pattern: &Pattern,
    candidates: Value<'e>,
    sort_options: SortOptions,
    mut history_ranks: Value<'e>,
    regexp_groups: Option<&RegexpGroups>,
    matcher: &mut Matcher,
) -> Result<Option<CandidateScan<'e>>> {
    let (values, mut source) = candidate_vector(env, candidates)?;
    let mut matches = Vec::new();
    let mut regexp_only = Vec::new();
    let mut scratch = Vec::new();
    for index in 0..values.len() {
        let history_rank = if history_ranks.is_not_nil() {
            let rank = history_ranks.car()?;
            history_ranks = history_ranks.cdr()?;
            rank
        } else {
            None
        };
        let value: Value = values.get(index)?;
        let owned: EmacsString;
        let text: &str = match &mut source {
            CandidateSource::Cached(cache) => cache.rows[index].as_str(),
            CandidateSource::Building { strings, rows, .. } => {
                // Score the frozen text, even if a live display string changes.
                rows.push(strings.get::<EmacsString>(index)?.0);
                &rows[index]
            }
            CandidateSource::Live => {
                owned = value.into_rust()?;
                &owned
            }
        };
        let utf32 = Utf32Str::new(text, &mut scratch);
        if let Some(score) = pattern.score(utf32, matcher) {
            matches.push(ScoredCandidate {
                value,
                score,
                history_rank,
                length: sort_options.ties_by_length.then(|| text.chars().count()),
                alphabetical_key: candidate_alphabetical_key(text, sort_options),
            });
        } else if let Some(match_priority) =
            regexp_groups.and_then(|groups| groups.match_quality(text, utf32, matcher))
        {
            regexp_only.push(RegexpOnlyCandidate {
                value,
                non_ascii: !text.is_ascii(),
                match_priority,
            });
        }
        if interrupt_after_processed(env, index + 1)? {
            return Ok(None);
        }
    }
    if let CandidateSource::Building { request, rows, .. } = source {
        // Lisp publishes the snapshot only after the complete bundle succeeds.
        request.set(1, Box::new(CandidateCache { rows }).into_lisp(env)?)?;
    }
    regexp_only.sort_by_key(|candidate| Reverse(candidate.match_priority));
    if input_pending(env)? {
        return Ok(None);
    }
    sort_scored_candidates(&mut matches);
    if input_pending(env)? {
        return Ok(None);
    }
    Ok(Some(CandidateScan {
        matches,
        regexp_only,
    }))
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

fn sort_scored_candidates<T>(matches: &mut [ScoredCandidate<T>]) {
    // Stable sorting preserves source order when all enabled keys tie.
    let key = |row: &ScoredCandidate<T>| {
        (
            Reverse(row.score),
            row.history_rank.is_none(),
            row.history_rank,
            row.length,
        )
    };
    matches.sort_by(|a, b| {
        key(a)
            .cmp(&key(b))
            .then_with(|| a.alphabetical_key.cmp(&b.alphabetical_key))
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    fn sort_data(
        index: usize,
        score: u32,
        history_rank: Option<usize>,
        length: Option<usize>,
        alphabetical_key: Option<&str>,
    ) -> ScoredCandidate<usize> {
        ScoredCandidate {
            value: index,
            score,
            history_rank,
            length,
            alphabetical_key: alphabetical_key.map(ToOwned::to_owned),
        }
    }

    fn sorted_indices(mut items: Vec<ScoredCandidate<usize>>) -> Vec<usize> {
        sort_scored_candidates(&mut items);
        items.into_iter().map(|item| item.value).collect()
    }

    #[test]
    fn equal_matches_keep_source_order() {
        assert_eq!(
            sorted_indices(vec![
                sort_data(0, 10, None, None, None),
                sort_data(1, 11, None, None, None),
                sort_data(2, 10, None, None, None),
                sort_data(3, 11, None, None, None),
            ]),
            vec![1, 3, 0, 2]
        );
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
