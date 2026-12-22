//! Build Emacs result lists, keeping scores and highlight positions aligned.

use emacs::{Env, Result, Value};
use nucleo_matcher::{pattern::Pattern, Matcher};

use super::scoring::CandidateScan;
use super::{input_pending, interrupt_after_processed};
use crate::matcher::matched_indices;
use crate::EmacsString;

pub(super) fn interrupted_bundle(env: &Env) -> Result<Value<'_>> {
    env.list((env.intern("nucleo-completion-interrupted")?, (), ()))
}

#[derive(Clone, Copy)]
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

#[allow(clippy::too_many_arguments, reason = "Emacs result fields")]
pub(super) fn build_bundle<'e>(
    env: &'e Env,
    pattern: &Pattern,
    matcher: &mut Matcher,
    scan: CandidateScan<'e>,
    highlight_limit: usize,
    all_scores: bool,
    priority: RegexpPriority,
    include_top: bool,
) -> Result<Value<'e>> {
    let CandidateScan {
        matches,
        regexp_only,
    } = scan;
    let nil = env.intern("nil")?;
    let mut before = Vec::new();
    let mut after = Vec::new();
    for (i, extra) in regexp_only.iter().enumerate() {
        if priority.promotes(extra.non_ascii) {
            before.push(extra.value);
        } else {
            after.push(extra.value);
        }
        if interrupt_after_processed(env, i + 1)? {
            return interrupted_bundle(env);
        }
    }
    let best = matches.first().map_or(1, |row| row.score);
    // Synthetic highlight entries and merged rows share a polling interval.
    let mut processed = 0;
    let mut prepend_extras =
        |side: &[Value<'e>], mut top: Value<'e>| -> Result<Option<Value<'e>>> {
            if include_top {
                for &value in side.iter().rev() {
                    top = env.cons(env.list((value, best, nil))?, top)?;
                    processed += 1;
                    if interrupt_after_processed(env, processed)? {
                        return Ok(None);
                    }
                }
            }
            Ok(Some(top))
        };
    let Some(mut top) = prepend_extras(&after, nil)? else {
        return interrupted_bundle(env);
    };
    // Only fuzzy hits consume highlight slots.
    for (i, row) in matches.iter().take(highlight_limit).rev().enumerate() {
        let text: EmacsString = row.value.into_rust()?;
        let mut indices = nil;
        if let Some(positions) = matched_indices(pattern, &text, matcher) {
            for index in positions.into_iter().rev() {
                indices = env.cons(index, indices)?;
            }
        }
        top = env.cons(env.list((row.value, row.score, indices))?, top)?;
        if interrupt_after_processed(env, i + 1)? {
            return interrupted_bundle(env);
        }
    }
    let Some(top) = prepend_extras(&before, top)? else {
        return interrupted_bundle(env);
    };
    let mut candidates = nil;
    let mut scores = nil;
    let rows = before
        .iter()
        .map(|&value| (value, best))
        .chain(matches.iter().map(|row| (row.value, row.score)))
        .chain(after.iter().map(|&value| (value, best)));
    for (value, score) in rows.rev() {
        candidates = env.cons(value, candidates)?;
        // No full score list exists when all matches are regexp-only.
        if all_scores && !matches.is_empty() {
            scores = env.cons(score, scores)?;
        }
        processed += 1;
        if interrupt_after_processed(env, processed)? {
            return interrupted_bundle(env);
        }
    }
    if input_pending(env)? {
        return interrupted_bundle(env);
    }
    env.list((
        candidates,
        top,
        scores,
        env.cons(before.len(), matches.len())?,
    ))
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
