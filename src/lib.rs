mod candidates;
mod filename;
mod hangul;
mod language_api;
mod language_filename;
mod languages;
mod matcher;
mod migemo;
mod migemo_dictionary;
mod regexp;

use emacs::{defun, Env, FromLisp, IntoLisp, Result, Value};

const MODULE_VERSION: &str = env!("CARGO_PKG_VERSION");

emacs::plugin_is_GPL_compatible!();

/// The emacs 0.21 String decoder strips all trailing NULs and assumes UTF-8.
/// Only the terminator added by copy_string_contents is outside the Lisp text.
struct EmacsString(String);

impl FromLisp<'_> for EmacsString {
    fn from_lisp(value: Value<'_>) -> Result<Self> {
        let size: usize = value.env.call("string-bytes", (value,))?.into_rust()?;
        let mut bytes = vec![0; size + 1];
        let len = value.copy_string_contents(&mut bytes)?.len();
        bytes.truncate(len);

        // Each unibyte character occupies one Emacs position, even when two
        // adjacent bytes happen to form a valid UTF-8 sequence.
        if !bytes.is_ascii() && !value.env.call("multibyte-string-p", (value,))?.is_not_nil() {
            return Ok(Self(bytes.into_iter().map(char::from).collect()));
        }
        // Emacs can copy surrogate code points as invalid UTF-8. Report
        // the same condition as copy_string_contents for non-Unicode text.
        match String::from_utf8(bytes) {
            Ok(text) => Ok(Self(text)),
            Err(_) => value.env.signal(
                "wrong-type-argument",
                (value.env.intern("unicode-string-p")?, value),
            ),
        }
    }
}

impl std::ops::Deref for EmacsString {
    type Target = str;

    fn deref(&self) -> &str {
        &self.0
    }
}

#[emacs::module(
    name = "nucleo-completion-module",
    defun_prefix = "nucleo-completion",
    mod_in_name = false
)]
fn init(_: &Env) -> Result<()> {
    Ok(())
}

#[defun]
fn module_version<'e>(env: &'e Env) -> Result<Value<'e>> {
    MODULE_VERSION.into_lisp(env)
}
