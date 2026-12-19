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

use emacs::{defun, Env, IntoLisp, Result, Value};

const MODULE_VERSION: &str = env!("CARGO_PKG_VERSION");

emacs::plugin_is_GPL_compatible!();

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
