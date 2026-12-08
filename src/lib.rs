// Copyright 2018-2024 the Deno authors. All rights reserved. MIT license.

#![deny(clippy::disallowed_methods)]
#![deny(clippy::disallowed_types)]
#![deny(clippy::unnecessary_wraps)]
#![deny(clippy::print_stderr)]
#![deny(clippy::print_stdout)]

/// Version of this crate, which may be useful for emit caches.
pub const VERSION: &str = env!("CARGO_PKG_VERSION");

#[cfg(feature = "cjs")]
mod cjs_parse;
#[cfg(feature = "dep_analysis")]
pub mod dep;
pub mod diagnostics;
#[cfg(feature = "emit")]
mod emit;
mod exports;
mod lexing;
mod owned_parsed_source;
mod parsed_source;
mod parsing;
#[cfg(feature = "scopes")]
mod scopes;
mod source_range;
mod str_ext;
mod text_changes;
#[cfg(feature = "transpiling")]
mod transpiling;
#[cfg(feature = "type_strip")]
mod type_strip;
mod types;

#[cfg(feature = "cjs")]
pub use cjs_parse::*;
pub use deno_media_type::*;
#[cfg(feature = "emit")]
pub use emit::*;
pub use exports::*;
pub use lexing::*;
pub use owned_parsed_source::*;
pub use parsed_source::*;
pub use parsing::*;
#[cfg(feature = "scopes")]
pub use scopes::*;
pub use source_range::*;
pub use str_ext::*;
pub use text_changes::*;
#[cfg(feature = "transpiling")]
pub use transpiling::*;
#[cfg(feature = "type_strip")]
pub use type_strip::*;
pub use types::*;

pub type ModuleSpecifier = url::Url;

/// Re-exports of oxc crates for consumers that need direct access.
pub mod oxc {
  pub use oxc::allocator;
  pub use oxc::ast;
  #[cfg(feature = "visit")]
  pub use oxc::ast_visit;
  #[cfg(feature = "codegen")]
  pub use oxc::codegen;
  pub use oxc::diagnostics;
  pub use oxc::parser;
  #[cfg(feature = "semantic")]
  pub use oxc::semantic;
  /// The `oxc_sourcemap` crate used by `oxc::codegen` (`CodegenReturn::map`).
  #[cfg(feature = "codegen")]
  pub use oxc_sourcemap as sourcemap;
  /// Re-export of `oxc::span` plus the string types (`Str`, `Ident`,
  /// `CompactStr`) that moved to `oxc::str` in oxc 0.134.
  pub mod span {
    pub use oxc::span::*;
    pub use oxc::str::{CompactStr, Ident, Str};
  }
  pub use oxc::str;
  pub use oxc::syntax;
  #[cfg(feature = "transpiling")]
  pub use oxc::transformer;
}
