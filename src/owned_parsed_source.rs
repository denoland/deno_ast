// Copyright 2018-2024 the Deno authors. All rights reserved. MIT license.

//! A [`ParsedSource`] bundled with the [`Allocator`] it was parsed into.
//!
//! A [`ParsedSource`] borrows from an arena allocator, so it can't outlive the
//! scope that owns the allocator. That makes it impossible to parse a module
//! once and keep the result around for later (ex. analyze a module while
//! building a module graph, then transpile it when loading the module).
//! [`OwnedParsedSource`] owns both, so it's `'static` and can be stored.
//!
//! ### `Send`
//!
//! `Allocator` is `Send`. `oxc_allocator::Vec` is not, but that restriction
//! only exists to prevent a `Vec` from being moved to a different thread than
//! its `Allocator`, which would allow multiple threads to allocate into the
//! same arena simultaneously.
//!
//! Here the `Allocator` and everything that points into it (the AST, module
//! record, tokens, etc.) live in the same self-referential cell and are moved
//! to another thread together. For that to hold, nothing in the cell may
//! point into a different allocator, and nothing pointing into the cell's
//! allocator may escape it:
//!
//! - The parsed source is only ever created by deno_ast's parser with the
//!   cell's allocator. There's intentionally no constructor that takes an
//!   arbitrary closure, because it could return a parsed source that points
//!   into another (ex. leaked) allocator.
//! - While the cell is alive, the parsed source is only accessible by shared
//!   reference, without access to the allocator. That can't be used to store
//!   references to other allocators in it (the only interior mutability is
//!   `Cell`s of ids in the AST and the lazily created `SourceTextInfo`).
//! - [`OwnedParsedSource::into_parsed_source`] gives out the allocator and
//!   the parsed source by value, but consumes the cell, which is dropped when
//!   the closure returns.
//! - The closures are generic over the arena lifetime, so their return value
//!   can't contain anything pointing into the arena.
//!
//! The other fields of [`ParsedSource`] are `Send` (asserted below), and the
//! values in the arena can't own anything like an `Rc`, because the arena does
//! not allow `Drop` types.
//!
//! This is the same reasoning `oxc_semantic` uses for `Scoping`.
//!
//! `OwnedParsedSource` is intentionally not `Sync`. The AST contains `Cell`s,
//! so two threads must not be able to get a `&ParsedSource` at the same time.

use std::sync::Arc;

use oxc::allocator::Allocator;

use crate::MediaType;
use crate::ModuleSpecifier;
use crate::ParseDiagnostic;
use crate::ParseParams;
use crate::ParsedSource;

mod cell {
  use super::*;

  /// Gets taken out when consuming the cell with
  /// [`OwnedParsedSource::into_parsed_source`].
  pub type MaybeParsedSource<'a> = Option<ParsedSource<'a>>;

  self_cell::self_cell!(
    pub struct OwnedParsedSourceCell {
      owner: Allocator,
      #[not_covariant]
      dependent: MaybeParsedSource,
    }
  );
}

/// A [`ParsedSource`] along with the [`Allocator`] it was parsed into.
///
/// Use this to store a parsed source so it can be used later without parsing
/// again.
pub struct OwnedParsedSource {
  cell: cell::OwnedParsedSourceCell,
  // copied out of the parsed source so they can be read without accessing
  // the cell
  specifier: ModuleSpecifier,
  media_type: MediaType,
  text: Arc<str>,
}

// SAFETY: See the module docs. The allocator and all the data that points
// into it are moved to another thread together, and none of it can be
// accessed outside of the cell.
unsafe impl Send for OwnedParsedSource {}

/// Ensures that the fields of `ParsedSource` that don't point into the arena
/// are `Send`. Keep this in sync with the fields of `ParsedSource`.
#[allow(dead_code)]
fn assert_non_arena_fields_are_send() {
  fn assert_send<T: Send>() {}
  assert_send::<ModuleSpecifier>();
  assert_send::<MediaType>();
  assert_send::<Arc<str>>();
  assert_send::<std::sync::OnceLock<crate::SourceTextInfo>>();
  assert_send::<crate::ParseDiagnostics>();
  assert_send::<Option<oxc::semantic::Scoping>>();
}

impl OwnedParsedSource {
  /// Parses the provided information into a new allocator, attempting to
  /// figure out if the provided text is for a script or a module.
  #[allow(clippy::result_large_err, reason = "matches parse_program")]
  pub fn parse_program(params: ParseParams) -> Result<Self, ParseDiagnostic> {
    Self::try_new(Allocator::default(), |allocator| {
      crate::parse_program(allocator, params)
    })
  }

  /// Parses the provided information into a new allocator as a module.
  #[allow(clippy::result_large_err, reason = "matches parse_module")]
  pub fn parse_module(params: ParseParams) -> Result<Self, ParseDiagnostic> {
    Self::try_new(Allocator::default(), |allocator| {
      crate::parse_module(allocator, params)
    })
  }

  /// Parses the provided information into a new allocator as a script.
  #[allow(clippy::result_large_err, reason = "matches parse_script")]
  pub fn parse_script(params: ParseParams) -> Result<Self, ParseDiagnostic> {
    Self::try_new(Allocator::default(), |allocator| {
      crate::parse_script(allocator, params)
    })
  }

  /// Note: This must stay private and only be called with deno_ast's parse
  /// functions. See the module docs.
  #[allow(clippy::result_large_err, reason = "ParseDiagnostic is large")]
  fn try_new(
    allocator: Allocator,
    parse: impl for<'a> FnOnce(
      &'a Allocator,
    ) -> Result<ParsedSource<'a>, ParseDiagnostic>,
  ) -> Result<Self, ParseDiagnostic> {
    let cell = cell::OwnedParsedSourceCell::try_new(allocator, |allocator| {
      parse(allocator).map(Some)
    })?;
    let (specifier, media_type, text) = cell.with_dependent(|_, parsed| {
      let parsed = parsed.as_ref().unwrap();
      (
        parsed.specifier().clone(),
        parsed.media_type(),
        parsed.text().clone(),
      )
    });
    Ok(Self {
      cell,
      specifier,
      media_type,
      text,
    })
  }

  pub fn specifier(&self) -> &ModuleSpecifier {
    &self.specifier
  }

  pub fn media_type(&self) -> MediaType {
    self.media_type
  }

  pub fn text(&self) -> &Arc<str> {
    &self.text
  }

  /// Calls the provided closure with a reference to the parsed source.
  pub fn with_parsed_source<R>(
    &self,
    func: impl for<'a> FnOnce(&ParsedSource<'a>) -> R,
  ) -> R {
    self
      .cell
      .with_dependent(|_, parsed| func(parsed.as_ref().unwrap()))
  }

  /// Consumes this, calling the provided closure with the owned parsed source
  /// and the allocator it was parsed into (ex. for transpiling).
  pub fn into_parsed_source<R>(
    mut self,
    func: impl for<'a> FnOnce(&'a Allocator, ParsedSource<'a>) -> R,
  ) -> R {
    self.cell.with_dependent_mut(|allocator, parsed| {
      func(allocator, parsed.take().unwrap())
    })
  }
}

impl std::fmt::Debug for OwnedParsedSource {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    f.debug_struct("OwnedParsedSource")
      .field("specifier", &self.specifier)
      .field("media_type", &self.media_type)
      .finish()
  }
}

#[cfg(test)]
mod test {
  use super::*;

  fn parse(text: &str) -> OwnedParsedSource {
    OwnedParsedSource::parse_program(ParseParams {
      specifier: ModuleSpecifier::parse("file:///mod.ts").unwrap(),
      text: text.into(),
      media_type: MediaType::TypeScript,
      capture_tokens: false,
      scope_analysis: false,
      maybe_source_type: None,
    })
    .unwrap()
  }

  #[test]
  fn stores_parsed_source() {
    let parsed = parse("export const a: number = 1;");
    assert_eq!(parsed.specifier().as_str(), "file:///mod.ts");
    assert_eq!(parsed.media_type(), MediaType::TypeScript);
    assert_eq!(parsed.text().as_ref(), "export const a: number = 1;");
    let len = parsed.with_parsed_source(|p| p.program().body.len());
    assert_eq!(len, 1);

    // can be moved to another thread
    let parsed = std::thread::spawn(move || parsed).join().unwrap();
    let is_module = parsed.into_parsed_source(|_, p| p.is_module());
    assert!(is_module);
  }

  #[cfg(feature = "transpiling")]
  #[test]
  fn transpiles_on_another_thread() {
    let parsed = parse("export const a: number = 1;");
    let text = std::thread::spawn(move || {
      parsed.into_parsed_source(|allocator, mut p| {
        p.transpile(
          allocator,
          &Default::default(),
          &Default::default(),
          &crate::EmitOptions {
            source_map: crate::SourceMapOption::None,
            ..Default::default()
          },
        )
        .unwrap()
        .text
      })
    })
    .join()
    .unwrap();
    assert_eq!(text, "export const a = 1;\n");
  }

  #[test]
  fn parse_error() {
    let result = OwnedParsedSource::parse_program(ParseParams {
      specifier: ModuleSpecifier::parse("file:///mod.ts").unwrap(),
      text: "const".into(),
      media_type: MediaType::TypeScript,
      capture_tokens: false,
      scope_analysis: false,
      maybe_source_type: None,
    });
    assert!(result.is_err());
  }
}
