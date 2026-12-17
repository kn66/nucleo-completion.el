//! Emacs entry points for reading expansion, dictionaries and direct language matches.

use std::borrow::Cow;

use emacs::{defun, Env, IntoLisp, Result, Value};

use crate::{filename, hangul, language_filename, languages, migemo, migemo_dictionary};

// Normalize only lookup syntax understood by the language matchers.  Candidate
// text and generic fuzzy patterns must retain their original characters.
fn normalize_language_query(query: &str) -> Cow<'_, str> {
    fn normalize_char(ch: char) -> char {
        if ch == '’' {
            '\''
        } else {
            filename::fold_width(ch)
        }
    }

    if query.chars().any(|ch| normalize_char(ch) != ch) {
        Cow::Owned(query.chars().map(normalize_char).collect())
    } else {
        Cow::Borrowed(query)
    }
}

/// Return an Emacs regexp for TERM using the bundled Japanese dictionary.
/// Return nil for unsupported terms or expansions exceeding the size limit.
#[defun]
fn migemo_regexp<'e>(env: &'e Env, term: String) -> Result<Value<'e>> {
    migemo::migemo_regexp(&normalize_language_query(&term)).into_lisp(env)
}

/// Return a text-only Emacs regexp for TERM in LANGUAGE, or nil when unsupported.
/// LANGUAGE is one of `japanese', `chinese', or `korean'.  The result is a
/// reading expansion; callers can add a quoted literal alternative as needed.
#[defun]
fn isearch_regexp<'e>(env: &'e Env, language: Value<'e>, term: String) -> Result<Value<'e>> {
    let term = normalize_language_query(&term);
    let expression = if language == env.intern("japanese")? {
        migemo::text_regexp(&term)
    } else if language == env.intern("chinese")? {
        languages::pinyin_regexp(&term)
    } else if language == env.intern("korean")? {
        languages::hangul_regexp(&term)
    } else {
        None
    };
    expression.into_lisp(env)
}

/// Import a local UTF-8 Migemo text dictionary from PATH.
#[defun]
fn migemo_load_dictionary<'e>(env: &'e Env, path: String) -> Result<Value<'e>> {
    let dictionary = migemo_dictionary::load(std::path::Path::new(&path))?;
    Box::new(migemo::MigemoDictionary(dictionary)).into_lisp(env)
}

/// Compile TERM with the bundled and optional local Japanese DICTIONARIES.
#[defun]
fn migemo_matcher<'e>(
    env: &'e Env,
    term: String,
    mut dictionaries: Value<'e>,
) -> Result<Value<'e>> {
    let mut extra = Vec::new();
    while dictionaries.is_not_nil() {
        extra.push(dictionaries.car::<&migemo::MigemoDictionary>()?);
        dictionaries = dictionaries.cdr()?;
    }
    migemo::MigemoMatcher::new(&normalize_language_query(&term), &extra)
        .map(languages::LanguageMatcher::Migemo)
        .map(Box::new)
        .into_lisp(env)
}

/// Return an Emacs regexp for pinyin TERM, including filename affixes.
/// Accept tone marks, tone numbers, ü, v, or u: and apostrophe syllable
/// boundaries.  Include alternative readings and a partial final syllable.
#[defun]
fn pinyin_regexp<'e>(env: &'e Env, term: String) -> Result<Value<'e>> {
    language_filename::regexp(
        &normalize_language_query(&term),
        language_filename::FilenameLanguage::Pinyin,
    )
    .into_lisp(env)
}

/// Return an Emacs regexp for Hangul TERM.
/// Allow complete syllables, initials, ASCII literals and filename affixes.
#[defun]
fn hangul_regexp<'e>(env: &'e Env, term: String) -> Result<Value<'e>> {
    language_filename::regexp(
        &normalize_language_query(&term),
        language_filename::FilenameLanguage::Hangul,
    )
    .into_lisp(env)
}

/// Compile TERM for direct matching in LANGUAGE.
/// The language symbol chinese-with-initials also accepts pinyin initials.
/// Return an opaque matcher, or nil for an unsupported term or language.
#[defun]
fn language_matcher<'e>(env: &'e Env, language: Value<'e>, term: String) -> Result<Value<'e>> {
    use language_filename::{FilenameLanguage, LanguageFilenameMatcher};
    use languages::{LanguageMatcher, PinyinInitialsMatcher, PinyinMatcher};

    let term = normalize_language_query(&term);
    let pinyin = || {
        LanguageFilenameMatcher::new(&term, FilenameLanguage::Pinyin)
            .map(LanguageMatcher::Filename)
            .or_else(|| PinyinMatcher::new(&term).map(LanguageMatcher::Pinyin))
    };
    let matcher = if language == env.intern("chinese")? {
        pinyin()
    } else if language == env.intern("korean")? {
        hangul::HangulMatcher::new(&term)
            .map(LanguageMatcher::Hangul)
            .or_else(|| {
                LanguageFilenameMatcher::new(&term, FilenameLanguage::Hangul)
                    .map(LanguageMatcher::Filename)
            })
    } else if language == env.intern("chinese-with-initials")? {
        let regular = pinyin();
        let initials = LanguageFilenameMatcher::new(&term, FilenameLanguage::PinyinInitials)
            .map(LanguageMatcher::Filename)
            .or_else(|| PinyinInitialsMatcher::new(&term).map(LanguageMatcher::PinyinInitials));
        match (regular, initials) {
            (Some(regular), Some(initials)) => Some(LanguageMatcher::PinyinWithInitials {
                regular: Box::new(regular),
                initials: Box::new(initials),
            }),
            (regular, initials) => regular.or(initials),
        }
    } else {
        None
    };
    matcher.map(Box::new).into_lisp(env)
}

/// Find the first match from character offset START in TEXT.
/// Return (BEGIN . END) in character offsets, or nil.
#[defun]
fn language_match<'e>(
    env: &'e Env,
    matcher: Value<'e>,
    text: String,
    start: usize,
    ignore_case: Value<'e>,
) -> Result<Value<'e>> {
    let matcher: &languages::LanguageMatcher = matcher.into_rust()?;
    match matcher.find(&text, start, ignore_case.is_not_nil()) {
        Some((begin, end)) => env.cons(begin, end),
        None => ().into_lisp(env),
    }
}

/// Return the best filename priority among MATCHERS for TEXT.
#[defun]
fn filename_match_priority<'e>(
    env: &'e Env,
    matchers: Value<'e>,
    text: String,
    ignore_case: Value<'e>,
) -> Result<Value<'e>> {
    best_match_priority(
        env,
        matchers,
        &text,
        ignore_case.is_not_nil(),
        languages::LanguageMatcher::has_filename_priority,
    )
}

/// Return the best language match priority among MATCHERS for TEXT.
#[defun]
fn language_match_priority<'e>(
    env: &'e Env,
    matchers: Value<'e>,
    text: String,
    ignore_case: Value<'e>,
) -> Result<Value<'e>> {
    best_match_priority(
        env,
        matchers,
        &text,
        ignore_case.is_not_nil(),
        languages::LanguageMatcher::has_match_priority,
    )
}

fn best_match_priority<'e>(
    env: &'e Env,
    mut matchers: Value<'e>,
    text: &str,
    ignore_case: bool,
    rankable: impl Fn(&languages::LanguageMatcher) -> bool,
) -> Result<Value<'e>> {
    let mut priority = 0;
    while matchers.is_not_nil() {
        let matcher = matchers.car::<&languages::LanguageMatcher>()?;
        if rankable(matcher) {
            priority = priority.max(matcher.match_quality(text, ignore_case).unwrap_or(0));
        }
        matchers = matchers.cdr()?;
    }
    usize::from(priority).into_lisp(env)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn language_query_normalization_is_narrow_and_borrows_unchanged_input() {
        assert!(matches!(
            normalize_language_query("lüe4 한글 日本語！"),
            Cow::Borrowed(_)
        ));
        assert_eq!(
            normalize_language_query("Ａｚ０９－＿．＇：’！"),
            "Az09-_.':'！"
        );
    }
}
