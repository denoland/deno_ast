// Copyright 2018-2024 the Deno authors. All rights reserved. MIT license.

//! Inlines the runtime helpers oxc's transformer references.
//!
//! oxc can only import helpers from a runtime package (its `Inline` helper
//! mode is unimplemented), but transpiled Deno code can't depend on one. The
//! transformer is configured to import helpers from [`HELPER_MODULE`] and
//! [`inline_helpers`] then replaces each of those imports with a function
//! declaration of the same name, like swc did.

use oxc::allocator::Allocator;
use oxc::ast::ast::Argument;
use oxc::ast::ast::BindingPattern;
use oxc::ast::ast::Expression;
use oxc::ast::ast::ImportDeclarationSpecifier;
use oxc::ast::ast::Program;
use oxc::ast::ast::Statement;
use oxc::ast_visit::VisitMut;
use oxc::parser::Parser;
use oxc::span::SPAN;
use oxc::span::SourceType;
use oxc::span::Span;

/// Module the transformer is told to import helpers from. It is never
/// emitted: every import of it is replaced by an inlined helper.
pub(super) const HELPER_MODULE: &str = "deno_ast:internal-helpers";

/// Helper sources, keyed by oxc's helper name. `__name__` is replaced with
/// the local name oxc gave the helper's import.
///
/// These are tslib's `__decorate`, `__metadata` and `__param`, which are what
/// the legacy decorators transform calls.
const HELPERS: &[(&str, &str)] = &[
  (
    "decorate",
    r#"function __name__(decorators, target, key, desc) {
  var c = arguments.length, r = c < 3 ? target : desc === null ? desc = Object.getOwnPropertyDescriptor(target, key) : desc, d;
  if (typeof Reflect === "object" && typeof Reflect.decorate === "function") r = Reflect.decorate(decorators, target, key, desc);
  else for (var i = decorators.length - 1; i >= 0; i--) if (d = decorators[i]) r = (c < 3 ? d(r) : c > 3 ? d(target, key, r) : d(target, key)) || r;
  return c > 3 && r && Object.defineProperty(target, key, r), r;
}"#,
  ),
  (
    "decorateMetadata",
    r#"function __name__(k, v) {
  if (typeof Reflect === "object" && typeof Reflect.metadata === "function") return Reflect.metadata(k, v);
}"#,
  ),
  (
    "decorateParam",
    r#"function __name__(paramIndex, decorator) {
  return function(target, key) {
    decorator(target, key, paramIndex);
  };
}"#,
  ),
];

/// Replaces the top-level imports (or `require`s, in scripts) of
/// [`HELPER_MODULE`] the transformer inserted with inlined helper functions.
///
/// Errors when a helper has no inline implementation.
pub(super) fn inline_helpers<'a>(
  allocator: &'a Allocator,
  program: &mut Program<'a>,
) -> Result<(), String> {
  let mut index = 0;
  while index < program.body.len() {
    let Some((local, helper)) = helper_import(&program.body[index]) else {
      index += 1;
      continue;
    };
    let Some((_, source)) = HELPERS.iter().find(|(name, _)| *name == helper)
    else {
      return Err(format!(
        "Transpiling this code needs the runtime helper `{helper}`, which deno_ast cannot inline."
      ));
    };
    let source = allocator.alloc_str(&source.replace("__name__", local));
    let ret = Parser::new(allocator, source, SourceType::mjs()).parse();
    debug_assert!(ret.diagnostics.is_empty(), "{:?}", ret.diagnostics);
    let mut helper_program = ret.program;
    // The helper's spans point into its own source, not the file's.
    ResetSpans.visit_program(&mut helper_program);
    let stmt = helper_program
      .body
      .pop()
      .expect("helper source has a statement");
    program.body[index] = stmt;
    index += 1;
  }
  Ok(())
}

/// If the statement imports a helper from [`HELPER_MODULE`], returns its local
/// name and the helper's name.
fn helper_import<'b>(stmt: &'b Statement<'_>) -> Option<(&'b str, &'b str)> {
  match stmt {
    // import _decorate from "<HELPER_MODULE>/helpers/decorate";
    Statement::ImportDeclaration(import) => {
      let helper = helper_name(import.source.value.as_str()?)?;
      let [ImportDeclarationSpecifier::ImportDefaultSpecifier(specifier)] =
        import.specifiers.as_ref()?.as_slice()
      else {
        return None;
      };
      Some((specifier.local.name.as_str(), helper))
    }
    // var _decorate = require("<HELPER_MODULE>/helpers/decorate");
    Statement::VariableDeclaration(decl) => {
      let [declarator] = decl.declarations.as_slice() else {
        return None;
      };
      let BindingPattern::BindingIdentifier(local) = &declarator.id else {
        return None;
      };
      let Some(Expression::CallExpression(call)) = &declarator.init else {
        return None;
      };
      if !call.callee.is_specific_id("require") {
        return None;
      }
      let [Argument::StringLiteral(source)] = call.arguments.as_slice() else {
        return None;
      };
      let helper = helper_name(source.value.as_str()?)?;
      Some((local.name.as_str(), helper))
    }
    _ => None,
  }
}

fn helper_name(specifier: &str) -> Option<&str> {
  specifier
    .strip_prefix(HELPER_MODULE)?
    .strip_prefix("/helpers/")
}

struct ResetSpans;

impl<'a> VisitMut<'a> for ResetSpans {
  fn visit_span(&mut self, span: &mut Span) {
    *span = SPAN;
  }
}
