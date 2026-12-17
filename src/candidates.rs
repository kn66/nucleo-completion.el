//! Emacs candidate search entry points and cooperative interruption.

mod bundle;
mod scoring;

use emacs::{defun, Env, Result, Value};
use nucleo_matcher::pattern::{Normalization, Pattern};

use crate::matcher::case_matching;
use crate::regexp::RegexpGroups;
use bundle::{
    build_merged_bundle, build_scored_candidate_bundle, interrupted_bundle, RegexpPriority,
};
use scoring::{
    candidate_vector, collect_history_entries, collect_history_ranks, needs_candidate_tie_data,
    score_lisp_candidates, score_lisp_candidates_with_ties, sort_scored_candidates,
    sort_scored_candidates_with_ties, HistoryRanks, SortOptions,
};

const INPUT_PENDING_CHECK_INTERVAL: usize = 256;

/// Ask Emacs whether new input is waiting.
///
/// The Emacs Lisp `input-pending-p` predicate lets the module cooperate with
/// `while-no-input`.  Callers abandon the current pass and return an explicit
/// interrupted bundle, so Lisp can reuse the last compatible filtered result
/// without confusing interruption with an ordinary search that found no matches.
fn input_pending(env: &Env) -> Result<bool> {
    let args: [Value; 0] = [];
    Ok(env.call("input-pending-p", args)?.is_not_nil())
}

fn input_pending_check_due(processed_count: usize) -> bool {
    processed_count.checked_rem(INPUT_PENDING_CHECK_INTERVAL) == Some(0)
}

fn interrupt_after_processed(env: &Env, processed_count: usize) -> Result<bool> {
    Ok(input_pending_check_due(processed_count) && input_pending(env)?)
}

#[allow(clippy::too_many_arguments, reason = "Emacs module API is positional")]
fn candidates_impl<'e>(
    env: &'e Env,
    pattern: String,
    candidates: Value<'e>,
    ignore_case: Value<'e>,
    sort_ties_by_length: Value<'e>,
    sort_ties_alphabetically: Value<'e>,
    history_ranks: Option<Value<'e>>,
    highlight_limit: Value<'e>,
    return_all_scores: Value<'e>,
    regexp_groups: Option<&RegexpGroups>,
) -> Result<Value<'e>> {
    if input_pending(env)? {
        return interrupted_bundle(env);
    }

    let ignore_case = ignore_case.is_not_nil();
    let sort_options =
        SortOptions::from_lisp(sort_ties_by_length, sort_ties_alphabetically, ignore_case);
    let history_ranks = match history_ranks {
        Some(value) => Some(collect_history_ranks(value)?),
        None => None,
    };
    let pattern = Pattern::parse(&pattern, case_matching(ignore_case), Normalization::Smart);
    let highlight_limit = highlight_limit.into_rust::<usize>()?;
    let return_all_scores = return_all_scores.is_not_nil();
    let candidates = candidate_vector(env, candidates)?;
    if needs_candidate_tie_data(sort_options, history_ranks.as_deref()) {
        let matches = match score_lisp_candidates_with_ties(
            env,
            &pattern,
            candidates,
            sort_options,
            history_ranks.as_deref().map(HistoryRanks::ByIndex).as_ref(),
            regexp_groups,
        )? {
            Some(matches) => matches,
            None => return interrupted_bundle(env),
        };

        if input_pending(env)? {
            return interrupted_bundle(env);
        }

        let regexp_only = matches.regexp_only;
        let matches = sort_scored_candidates_with_ties(matches.matches);

        if input_pending(env)? {
            return interrupted_bundle(env);
        }

        build_scored_candidate_bundle(
            env,
            &pattern,
            &matches,
            highlight_limit,
            return_all_scores,
            regexp_groups.map(|_| regexp_only.as_slice()),
        )
    } else {
        let matches = match score_lisp_candidates(env, &pattern, candidates, regexp_groups)? {
            Some(matches) => matches,
            None => return interrupted_bundle(env),
        };

        if input_pending(env)? {
            return interrupted_bundle(env);
        }

        let regexp_only = matches.regexp_only;
        let matches = sort_scored_candidates(matches.matches);

        if input_pending(env)? {
            return interrupted_bundle(env);
        }

        build_scored_candidate_bundle(
            env,
            &pattern,
            &matches,
            highlight_limit,
            return_all_scores,
            regexp_groups.map(|_| regexp_only.as_slice()),
        )
    }
}

#[allow(clippy::too_many_arguments, reason = "Emacs module API is positional")]
#[defun]
fn candidates<'e>(
    env: &'e Env,
    pattern: String,
    candidates: Value<'e>,
    ignore_case: Value<'e>,
    sort_ties_by_length: Value<'e>,
    sort_ties_alphabetically: Value<'e>,
    highlight_limit: Value<'e>,
    return_all_scores: Value<'e>,
) -> Result<Value<'e>> {
    candidates_impl(
        env,
        pattern,
        candidates,
        ignore_case,
        sort_ties_by_length,
        sort_ties_alphabetically,
        None,
        highlight_limit,
        return_all_scores,
        None,
    )
}

#[allow(clippy::too_many_arguments, reason = "Emacs module API is positional")]
#[defun]
fn candidates_with_history<'e>(
    env: &'e Env,
    pattern: String,
    candidates: Value<'e>,
    ignore_case: Value<'e>,
    sort_ties_by_length: Value<'e>,
    sort_ties_alphabetically: Value<'e>,
    history_ranks: Value<'e>,
    highlight_limit: Value<'e>,
    return_all_scores: Value<'e>,
) -> Result<Value<'e>> {
    candidates_impl(
        env,
        pattern,
        candidates,
        ignore_case,
        sort_ties_by_length,
        sort_ties_alphabetically,
        Some(history_ranks),
        highlight_limit,
        return_all_scores,
        None,
    )
}

/// Return fuzzy matches and candidates matching every regexp group but not fuzzy.
/// Return `nucleo-completion-unsupported-regexp` when native matching cannot
/// preserve Emacs regexp semantics, allowing Lisp to use its original path.
#[allow(clippy::too_many_arguments, reason = "Emacs module API is positional")]
#[defun]
fn candidates_with_regexp_groups<'e>(
    env: &'e Env,
    pattern: String,
    candidates: Value<'e>,
    ignore_case: Value<'e>,
    sort_ties_by_length: Value<'e>,
    sort_ties_alphabetically: Value<'e>,
    history_ranks: Value<'e>,
    highlight_limit: Value<'e>,
    return_all_scores: Value<'e>,
    regexp_groups: Value<'e>,
) -> Result<Value<'e>> {
    if input_pending(env)? {
        return interrupted_bundle(env);
    }
    if ignore_case.is_not_nil() {
        return env.intern("nucleo-completion-unsupported-regexp");
    }
    let Some(groups) = RegexpGroups::from_lisp(regexp_groups, false)? else {
        return env.intern("nucleo-completion-unsupported-regexp");
    };
    candidates_impl(
        env,
        pattern,
        candidates,
        ignore_case,
        sort_ties_by_length,
        sort_ties_alphabetically,
        history_ranks.is_not_nil().then_some(history_ranks),
        highlight_limit,
        return_all_scores,
        Some(&groups),
    )
}

/// Return merged candidates, top information, scores, and a fuzzy match span.
/// The fourth slot is (BEFORE-COUNT . FUZZY-COUNT), identifying the fuzzy
/// candidates within the merged result.
/// HISTORY-ENTRIES is an alist of normalized candidate strings and integer ranks.
/// Non-nil REGEXP-GROUPS adds regexp-only matches according to REGEXP-PRIORITY;
/// INCLUDE-REGEXP-TOP-INFO adds synthetic top entries without reducing the
/// number of highlighted fuzzy matches.  Unsupported regexp semantics return
/// `nucleo-completion-unsupported-regexp' for the Lisp fallback.
#[allow(clippy::too_many_arguments, reason = "Emacs module API is positional")]
#[defun]
fn candidates_with_options<'e>(
    env: &'e Env,
    pattern: String,
    candidates: Value<'e>,
    ignore_case: Value<'e>,
    sort_ties_by_length: Value<'e>,
    sort_ties_alphabetically: Value<'e>,
    history_entries: Value<'e>,
    highlight_limit: Value<'e>,
    return_all_scores: Value<'e>,
    regexp_groups: Value<'e>,
    regexp_priority: Value<'e>,
    include_regexp_top_info: Value<'e>,
) -> Result<Value<'e>> {
    if input_pending(env)? {
        return interrupted_bundle(env);
    }
    let groups = if regexp_groups.is_not_nil() {
        let Some(groups) = RegexpGroups::from_lisp(regexp_groups, ignore_case.is_not_nil())? else {
            return env.intern("nucleo-completion-unsupported-regexp");
        };
        Some(groups)
    } else {
        None
    };
    let Some(history) = collect_history_entries(env, history_entries)? else {
        return interrupted_bundle(env);
    };
    let priority = if regexp_priority == env.intern("before")? {
        RegexpPriority::Before
    } else if regexp_priority == env.intern("after")? {
        RegexpPriority::After
    } else {
        RegexpPriority::NonAscii
    };
    let ignore_case = ignore_case.is_not_nil();
    let options =
        SortOptions::from_lisp(sort_ties_by_length, sort_ties_alphabetically, ignore_case);
    let pattern = Pattern::parse(&pattern, case_matching(ignore_case), Normalization::Smart);
    let limit: usize = highlight_limit.into_rust()?;
    let all_scores = return_all_scores.is_not_nil();
    let include_top = include_regexp_top_info.is_not_nil();
    let candidates = candidate_vector(env, candidates)?;
    if !history.is_empty() || options.ties_by_length || options.ties_alphabetically {
        let resolver = HistoryRanks::ByText(&history);
        let Some(scan) = score_lisp_candidates_with_ties(
            env,
            &pattern,
            candidates,
            options,
            Some(&resolver),
            groups.as_ref(),
        )?
        else {
            return interrupted_bundle(env);
        };
        if input_pending(env)? {
            return interrupted_bundle(env);
        }
        let matches = sort_scored_candidates_with_ties(scan.matches);
        if input_pending(env)? {
            return interrupted_bundle(env);
        }
        build_merged_bundle(
            env,
            &pattern,
            &matches,
            &scan.regexp_only,
            priority,
            limit,
            all_scores,
            include_top,
        )
    } else {
        let Some(scan) = score_lisp_candidates(env, &pattern, candidates, groups.as_ref())? else {
            return interrupted_bundle(env);
        };
        if input_pending(env)? {
            return interrupted_bundle(env);
        }
        let matches = sort_scored_candidates(scan.matches);
        if input_pending(env)? {
            return interrupted_bundle(env);
        }
        build_merged_bundle(
            env,
            &pattern,
            &matches,
            &scan.regexp_only,
            priority,
            limit,
            all_scores,
            include_top,
        )
    }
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
