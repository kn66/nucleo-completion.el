//! Emacs candidate search entry points and cooperative interruption.

mod bundle;
mod scoring;

use emacs::{defun, Env, Result, Value};
use nucleo_matcher::pattern::{Normalization, Pattern};

use crate::matcher::case_matching;
use crate::regexp::RegexpGroups;
use crate::EmacsString;
use bundle::{build_bundle, interrupted_bundle, RegexpPriority};
use scoring::{rank_candidates, SortOptions};

const INPUT_PENDING_CHECK_INTERVAL: usize = 256;

// Distinguish interrupted scans from empty results so Lisp can reuse a saved list.
fn input_pending(env: &Env) -> Result<bool> {
    Ok(env.call("input-pending-p", [])?.is_not_nil())
}

fn input_pending_check_due(processed_count: usize) -> bool {
    processed_count.checked_rem(INPUT_PENDING_CHECK_INTERVAL) == Some(0)
}

fn interrupt_after_processed(env: &Env, processed_count: usize) -> Result<bool> {
    Ok(input_pending_check_due(processed_count) && input_pending(env)?)
}

/// Return merged candidates, top information, scores, and a fuzzy match span.
/// The fourth slot is (BEFORE-COUNT . FUZZY-COUNT), identifying the fuzzy
/// candidates within the merged result.
/// HISTORY-RANKS parallels CANDIDATES, preserving distinct frontend markers.
/// Non-nil REGEXP-GROUPS adds regexp-only matches according to REGEXP-PRIORITY;
/// INCLUDE-REGEXP-TOP-INFO adds synthetic top entries without reducing the
/// number of highlighted fuzzy matches.  Unsupported regexp semantics return
/// `nucleo-completion-unsupported-regexp' for the Lisp fallback.
#[allow(clippy::too_many_arguments, reason = "Emacs module API is positional")]
#[defun]
fn scan<'e>(
    env: &'e Env,
    pattern: EmacsString,
    candidates: Value<'e>,
    ignore_case: Value<'e>,
    sort_ties_by_length: Value<'e>,
    sort_ties_alphabetically: Value<'e>,
    highlight_limit: Value<'e>,
    return_all_scores: Value<'e>,
    history_ranks: Value<'e>,
    regexp_groups: Value<'e>,
    regexp_priority: Value<'e>,
    include_regexp_top_info: Value<'e>,
) -> Result<Value<'e>> {
    let priority = if regexp_priority == env.intern("before")? {
        RegexpPriority::Before
    } else if regexp_priority == env.intern("after")? {
        RegexpPriority::After
    } else {
        RegexpPriority::NonAscii
    };
    if input_pending(env)? {
        return interrupted_bundle(env);
    }
    let ignore_case = ignore_case.is_not_nil();
    let groups = if regexp_groups.is_not_nil() {
        let Some(groups) = RegexpGroups::from_lisp(regexp_groups, ignore_case)? else {
            return env.intern("nucleo-completion-unsupported-regexp");
        };
        Some(groups)
    } else {
        None
    };
    let sort = SortOptions {
        ties_by_length: sort_ties_by_length.is_not_nil(),
        ties_alphabetically: sort_ties_alphabetically.is_not_nil(),
        ignore_case,
    };
    let pattern = Pattern::parse(&pattern, case_matching(ignore_case), Normalization::Smart);
    let limit = highlight_limit.into_rust()?;
    let mut matcher = crate::matcher::new_matcher();
    let Some(scan) = rank_candidates(
        env,
        &pattern,
        candidates,
        sort,
        history_ranks,
        groups.as_ref(),
        &mut matcher,
    )?
    else {
        return interrupted_bundle(env);
    };
    build_bundle(
        env,
        &pattern,
        &mut matcher,
        scan,
        limit,
        return_all_scores.is_not_nil(),
        priority,
        include_regexp_top_info.is_not_nil(),
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn input_pending_check_due_runs_at_interval() {
        assert!(!input_pending_check_due(1));
        assert!(!input_pending_check_due(INPUT_PENDING_CHECK_INTERVAL - 1));
        assert!(input_pending_check_due(INPUT_PENDING_CHECK_INTERVAL));
        assert!(input_pending_check_due(INPUT_PENDING_CHECK_INTERVAL * 2));
    }
}
