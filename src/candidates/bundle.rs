//! Build Emacs result lists, keeping scores and highlight positions aligned.

use emacs::{Env, IntoLisp, Result, Value};
use nucleo_matcher::pattern::Pattern;

use super::scoring::{RegexpOnlyCandidate, ScoredCandidateEntry};
use super::{input_pending, interrupt_after_processed};
use crate::matcher::{matched_indices_into, with_matcher, MatchIndicesScratch};

fn indices_to_lisp<'e>(env: &'e Env, indices: &[u32]) -> Result<Value<'e>> {
    let mut result = env.intern("nil")?;
    for &index in indices.iter().rev() {
        result = env.cons(index.into_lisp(env)?, result)?;
    }
    Ok(result)
}

fn build_list_3<'e>(env: &'e Env, a: Value<'e>, b: Value<'e>, c: Value<'e>) -> Result<Value<'e>> {
    let nil = env.intern("nil")?;
    env.cons(a, env.cons(b, env.cons(c, nil)?)?)
}

pub(super) fn interrupted_bundle<'e>(env: &'e Env) -> Result<Value<'e>> {
    let nil = env.intern("nil")?;
    let sentinel = env.intern("nucleo-completion-interrupted")?;
    build_list_3(env, sentinel, nil, nil)
}

fn build_scored_candidate_list<'e, T>(env: &'e Env, matches: &[T]) -> Result<Option<Value<'e>>>
where
    T: ScoredCandidateEntry<'e>,
{
    let nil = env.intern("nil")?;
    let mut candidates_list = nil;
    let mut processed_count = 0;
    for scored in matches.iter().rev() {
        candidates_list = env.cons(scored.value(), candidates_list)?;
        processed_count += 1;
        if interrupt_after_processed(env, processed_count)? {
            return Ok(None);
        }
    }
    Ok(Some(candidates_list))
}

fn build_scored_top_info<'e, T>(
    env: &'e Env,
    pattern: &Pattern,
    matches: &[T],
    highlight_limit: usize,
) -> Result<Option<Value<'e>>>
where
    T: ScoredCandidateEntry<'e>,
{
    build_scored_top_info_onto(env, pattern, matches, highlight_limit, env.intern("nil")?)
}

fn build_scored_top_info_onto<'e, T>(
    env: &'e Env,
    pattern: &Pattern,
    matches: &[T],
    highlight_limit: usize,
    tail: Value<'e>,
) -> Result<Option<Value<'e>>>
where
    T: ScoredCandidateEntry<'e>,
{
    let nil = env.intern("nil")?;
    let mut top_info = tail;
    let mut scratch = MatchIndicesScratch::default();
    let mut processed_count = 0;
    for scored in matches.iter().take(highlight_limit).rev() {
        let value = scored.value();
        let text: String = value.into_rust()?;
        let indices_value = with_matcher(|matcher| {
            match matched_indices_into(pattern, &text, matcher, &mut scratch) {
                Some(indices) => indices_to_lisp(env, indices),
                None => Ok(nil),
            }
        })?;
        let entry = env.cons(
            value,
            env.cons(
                scored.score().into_lisp(env)?,
                env.cons(indices_value, nil)?,
            )?,
        )?;
        top_info = env.cons(entry, top_info)?;
        processed_count += 1;
        if interrupt_after_processed(env, processed_count)? {
            return Ok(None);
        }
    }
    Ok(Some(top_info))
}

fn build_scored_full_scores<'e, T>(
    env: &'e Env,
    matches: &[T],
    return_all_scores: bool,
) -> Result<Option<Value<'e>>>
where
    T: ScoredCandidateEntry<'e>,
{
    let nil = env.intern("nil")?;
    if !return_all_scores {
        return Ok(Some(nil));
    }

    let mut full_scores = nil;
    let mut processed_count = 0;
    for scored in matches.iter().rev() {
        full_scores = env.cons(scored.score().into_lisp(env)?, full_scores)?;
        processed_count += 1;
        if interrupt_after_processed(env, processed_count)? {
            return Ok(None);
        }
    }
    Ok(Some(full_scores))
}

pub(super) fn build_scored_candidate_bundle<'e, T>(
    env: &'e Env,
    pattern: &Pattern,
    matches: &[T],
    highlight_limit: usize,
    return_all_scores: bool,
    regexp_only: Option<&[RegexpOnlyCandidate<'e>]>,
) -> Result<Value<'e>>
where
    T: ScoredCandidateEntry<'e>,
{
    let Some(candidates_list) = build_scored_candidate_list(env, matches)? else {
        return interrupted_bundle(env);
    };
    if input_pending(env)? {
        return interrupted_bundle(env);
    }
    let Some(top_info) = build_scored_top_info(env, pattern, matches, highlight_limit)? else {
        return interrupted_bundle(env);
    };
    if input_pending(env)? {
        return interrupted_bundle(env);
    }
    let Some(full_scores) = build_scored_full_scores(env, matches, return_all_scores)? else {
        return interrupted_bundle(env);
    };
    if input_pending(env)? {
        return interrupted_bundle(env);
    }
    if let Some(regexp_only) = regexp_only {
        let mut extras = env.intern("nil")?;
        for (index, candidate) in regexp_only.iter().rev().enumerate() {
            extras = env.cons(candidate.value, extras)?;
            if interrupt_after_processed(env, index + 1)? {
                return interrupted_bundle(env);
            }
        }
        if input_pending(env)? {
            return interrupted_bundle(env);
        }
        let tail = env.cons(extras, env.intern("nil")?)?;
        env.cons(
            candidates_list,
            env.cons(top_info, env.cons(full_scores, tail)?)?,
        )
    } else {
        build_list_3(env, candidates_list, top_info, full_scores)
    }
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub(super) enum RegexpPriority {
    Before,
    After,
    NonAscii,
}

impl RegexpPriority {
    fn promotes(self, non_ascii: bool) -> bool {
        match self {
            Self::Before => true,
            Self::After => false,
            Self::NonAscii => non_ascii,
        }
    }
}

// Construct each result directly in reverse order, keeping the fuzzy highlight
// limit independent of the number of promoted regexp matches.
#[allow(
    clippy::too_many_arguments,
    reason = "Bundle assembly keeps options explicit"
)]
pub(super) fn build_merged_bundle<'e, T: ScoredCandidateEntry<'e>>(
    env: &'e Env,
    pattern: &Pattern,
    matches: &[T],
    extras: &[RegexpOnlyCandidate<'e>],
    priority: RegexpPriority,
    highlight_limit: usize,
    return_all_scores: bool,
    include_top_info: bool,
) -> Result<Value<'e>> {
    let mut before = Vec::new();
    let mut after = Vec::new();
    for (index, candidate) in extras.iter().enumerate() {
        if priority.promotes(candidate.non_ascii) {
            before.push(candidate.value);
        } else {
            after.push(candidate.value);
        }
        if interrupt_after_processed(env, index + 1)? {
            return interrupted_bundle(env);
        }
    }
    let nil = env.intern("nil")?;
    let score = matches.first().map_or(1, |candidate| candidate.score());
    // The compatibility merge extends full scores only when fuzzy scores exist.
    let return_all_scores = return_all_scores && !matches.is_empty();
    let mut candidates = nil;
    let mut scores = nil;
    let mut count = 0;
    let mut tail = nil;
    if include_top_info {
        for &value in after.iter().rev() {
            let entry = build_list_3(env, value, score.into_lisp(env)?, nil)?;
            tail = env.cons(entry, tail)?;
            count += 1;
            if interrupt_after_processed(env, count)? {
                return interrupted_bundle(env);
            }
        }
    }
    let Some(mut top) = build_scored_top_info_onto(env, pattern, matches, highlight_limit, tail)?
    else {
        return interrupted_bundle(env);
    };
    if include_top_info {
        for &value in before.iter().rev() {
            let entry = build_list_3(env, value, score.into_lisp(env)?, nil)?;
            top = env.cons(entry, top)?;
            count += 1;
            if interrupt_after_processed(env, count)? {
                return interrupted_bundle(env);
            }
        }
    }
    for &value in after.iter().rev() {
        candidates = env.cons(value, candidates)?;
        if return_all_scores {
            scores = env.cons(score.into_lisp(env)?, scores)?;
        }
        count += 1;
        if interrupt_after_processed(env, count)? {
            return interrupted_bundle(env);
        }
    }
    for candidate in matches.iter().rev() {
        candidates = env.cons(candidate.value(), candidates)?;
        if return_all_scores {
            scores = env.cons(candidate.score().into_lisp(env)?, scores)?;
        }
        count += 1;
        if interrupt_after_processed(env, count)? {
            return interrupted_bundle(env);
        }
    }
    for &value in before.iter().rev() {
        candidates = env.cons(value, candidates)?;
        if return_all_scores {
            scores = env.cons(score.into_lisp(env)?, scores)?;
        }
        count += 1;
        if interrupt_after_processed(env, count)? {
            return interrupted_bundle(env);
        }
    }
    if input_pending(env)? {
        return interrupted_bundle(env);
    }
    let fuzzy_span = env.cons(before.len().into_lisp(env)?, matches.len().into_lisp(env)?)?;
    let tail = env.cons(fuzzy_span, nil)?;
    env.cons(candidates, env.cons(top, env.cons(scores, tail)?)?)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn regexp_priority_partitions_in_source_order() {
        let values = ["ascii", "日本語", "ascii", "é"];
        for (priority, expected_before, expected_after) in [
            (
                RegexpPriority::Before,
                vec!["ascii", "日本語", "ascii", "é"],
                vec![],
            ),
            (
                RegexpPriority::After,
                vec![],
                vec!["ascii", "日本語", "ascii", "é"],
            ),
            (
                RegexpPriority::NonAscii,
                vec!["日本語", "é"],
                vec!["ascii", "ascii"],
            ),
        ] {
            let (before, after): (Vec<_>, Vec<_>) = values
                .iter()
                .copied()
                .partition(|s| priority.promotes(!s.is_ascii()));
            assert_eq!(before, expected_before);
            assert_eq!(after, expected_after);
        }
    }
}
