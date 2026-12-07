// Copyright 2018-2024 the Deno authors. All rights reserved. MIT license.

//! Strips TypeScript syntax by replacing it with whitespace, so the remaining
//! JavaScript keeps its positions (no source map needed).
//!
//! This is a port of `swc_ts_fast_strip`'s strip-only mode, which deno_ast
//! used before moving to oxc. Like it, it errors on TypeScript syntax that has
//! runtime semantics (ex. enums), which can't be stripped.

use deno_error::JsError;
use oxc::allocator::Allocator;
use oxc::ast::ast::*;
use oxc::ast_visit::Visit;
use oxc::ast_visit::walk;
use oxc::parser::Kind;
use oxc::parser::ParseOptions;
use oxc::parser::Parser;
use oxc::parser::Token;
use oxc::parser::config::TokensParserConfig;
use oxc::span::GetSpan;
use oxc::span::SourceType;
use oxc::span::Span;
use thiserror::Error;
use url::Url;

use crate::ParseDiagnostic;
use crate::ParseDiagnosticsError;
use crate::SourceTextInfo;
use crate::parsing::first_module_decl_span;
use crate::parsing::is_ignored_diagnostic;
use crate::parsing::is_non_fatal_diagnostic;
use crate::parsing::label_binary_file_diagnostics;

pub struct TypeStripOptions {
  /// Whether to parse the code as a module (`Some(true)`) or a script
  /// (`Some(false)`). `None` detects it from the code.
  pub module: Option<bool>,
}

#[derive(Debug, Error, JsError)]
pub enum TypeStripError {
  /// The code can't be parsed.
  #[class(syntax)]
  #[error(transparent)]
  InvalidSyntax(ParseDiagnosticsError),
  /// The code uses TypeScript syntax that can't be stripped, because it has
  /// runtime semantics (ex. an enum).
  #[class(type)]
  #[error(transparent)]
  UnsupportedSyntax(ParseDiagnosticsError),
}

/// Type strips the given source.
pub fn type_strip(
  filename: &Url,
  code: String,
  options: TypeStripOptions,
) -> Result<String, TypeStripError> {
  // the BOM is removed, like swc_ts_fast_strip did
  let text = code.strip_prefix('\u{FEFF}').unwrap_or(&code);
  let source_type = match options.module {
    Some(true) => SourceType::ts(),
    Some(false) => SourceType::ts().with_script(true),
    None => SourceType::ts().with_unambiguous(true),
  };
  let allocator = Allocator::default();
  let mut ret = Parser::new(&allocator, text, source_type)
    .with_options(ParseOptions {
      parse_regular_expression: false,
      ..Default::default()
    })
    .with_config(TokensParserConfig)
    .parse();
  label_binary_file_diagnostics(&mut ret.diagnostics, text, source_type);

  let source = || SourceTextInfo::from_string(text.to_string());
  let syntax_errors = ret
    .diagnostics
    .into_iter()
    .filter(|diagnostic| {
      !is_ignored_diagnostic(diagnostic)
        && !is_non_fatal_diagnostic(diagnostic, &ret.program)
    })
    .collect::<Vec<_>>();
  if ret.fatal_error || !syntax_errors.is_empty() {
    let source = source();
    let mut diagnostics = syntax_errors
      .into_iter()
      .map(|diagnostic| {
        ParseDiagnostic::from_oxc_diagnostic(
          diagnostic,
          filename,
          source.clone(),
        )
      })
      .collect::<Vec<_>>();
    if diagnostics.is_empty() {
      diagnostics.push(ParseDiagnostic::from_message(
        "Parser panicked".to_string(),
        filename,
        source,
        Span::new(0, 0),
      ));
    }
    return Err(TypeStripError::InvalidSyntax(ParseDiagnosticsError(
      diagnostics,
    )));
  }

  // oxc accepts module syntax in a script
  if source_type.is_script()
    && let Some(span) = first_module_decl_span(&ret.program)
  {
    return Err(TypeStripError::InvalidSyntax(ParseDiagnosticsError(vec![
      ParseDiagnostic::from_message(
        "'import', and 'export' cannot be used outside of module code"
          .to_string(),
        filename,
        source(),
        span,
      ),
    ])));
  }

  let mut tokens = ret
    .tokens
    .iter()
    .copied()
    .filter(|token| token.kind() != Kind::Eof)
    .collect::<Vec<_>>();
  tokens.sort_by_key(|token| token.start());

  let mut strip = TsStrip {
    src: text,
    tokens,
    replacements: Vec::new(),
    overwrites: Vec::new(),
    errors: Vec::new(),
  };
  // `module` errors are reported on their own, like swc_ts_fast_strip
  strip.check_module_keyword(&ret.program.body);
  if strip.errors.is_empty() {
    strip.visit_program(&ret.program);
  }
  if !strip.errors.is_empty() {
    let source = source();
    return Err(TypeStripError::UnsupportedSyntax(ParseDiagnosticsError(
      strip
        .errors
        .into_iter()
        .map(|(span, message)| {
          ParseDiagnostic::from_message(
            message.to_string(),
            filename,
            source.clone(),
            span,
          )
        })
        .collect(),
    )));
  }

  Ok(strip.apply())
}

const ENUM_ERROR: &str = "TypeScript enum is not supported in strip-only mode";
const NAMESPACE_ERROR: &str =
  "TypeScript namespace declaration is not supported in strip-only mode";
const PARAMETER_PROPERTY_ERROR: &str =
  "TypeScript parameter property is not supported in strip-only mode";
const IMPORT_EQUALS_ERROR: &str =
  "TypeScript import equals declaration is not supported in strip-only mode";
const EXPORT_ASSIGNMENT_ERROR: &str =
  "TypeScript export assignment is not supported in strip-only mode";
const MODULE_KEYWORD_ERROR: &str =
  "`module` keyword is not supported. Use `namespace` instead.";
const TYPE_ASSERTION_ERROR: &str = "The angle-bracket syntax for type assertions, `<T>expr`, is not supported in type strip mode. Instead, use the 'as' syntax: `expr as T`.";

struct TsStrip<'s> {
  src: &'s str,
  /// Tokens sorted by position.
  tokens: Vec<Token>,
  /// Ranges replaced with whitespace.
  replacements: Vec<Span>,
  /// Single bytes overwritten with an ASCII character, after the replacements.
  overwrites: Vec<(u32, u8)>,
  errors: Vec<(Span, &'static str)>,
}

impl TsStrip<'_> {
  fn blank(&mut self, span: Span) {
    self.replacements.push(span);
  }

  fn overwrite(&mut self, pos: u32, value: u8) {
    self.overwrites.push((pos, value));
  }

  fn error(&mut self, span: Span, message: &'static str) {
    self.errors.push((span, message));
  }

  /// Index of the first token starting at or after `pos`.
  fn next_token_index(&self, pos: u32) -> usize {
    self.tokens.partition_point(|token| token.start() < pos)
  }

  fn next_token(&self, pos: u32) -> Option<Token> {
    self.tokens.get(self.next_token_index(pos)).copied()
  }

  /// Index of the last token starting at or before `pos`.
  fn token_index_at_or_before(&self, pos: u32) -> Option<usize> {
    self
      .tokens
      .partition_point(|token| token.start() <= pos)
      .checked_sub(1)
  }

  /// The last token starting before `pos`.
  fn token_before(&self, pos: u32) -> Option<Token> {
    let index = self
      .tokens
      .partition_point(|token| token.start() < pos)
      .checked_sub(1)?;
    Some(self.tokens[index])
  }

  /// Blanks the token at or after `pos` if it's of the given kind.
  fn blank_token_after(&mut self, pos: u32, kind: Kind) {
    if let Some(token) = self.next_token(pos) {
      debug_assert_eq!(token.kind(), kind);
      if token.kind() == kind {
        self.blank(token.span());
      }
    }
  }

  /// Blanks a type-only specifier along with its trailing comma.
  fn blank_list_item(&mut self, span: Span) {
    let span = match self.next_token(span.end) {
      Some(comma) if comma.kind() == Kind::Comma => span.merge(comma.span()),
      _ => span,
    };
    self.blank(span);
  }

  /// Start of a property key, including the `[` of a computed key.
  fn key_start(&self, key: &PropertyKey<'_>) -> u32 {
    let start = key.span().start;
    if is_computed(key)
      && let Some(token) = self.token_before(start)
      && token.kind() == Kind::LBrack
    {
      token.start()
    } else {
      start
    }
  }

  /// End of a property key, including the `]` of a computed key.
  fn key_end(&self, key: &PropertyKey<'_>) -> u32 {
    let end = key.span().end;
    if is_computed(key)
      && let Some(token) = self.next_token(end)
      && token.kind() == Kind::RBrack
    {
      token.end()
    } else {
      end
    }
  }

  /// Adds a semicolon before a removed statement when the code following it
  /// would otherwise continue the preceding statement.
  fn fix_asi(&mut self, span: Span) {
    let Some(index) = self.token_index_at_or_before(span.start) else {
      return;
    };
    if index == 0 {
      // the first token
      return;
    }
    let prev = self.tokens[index - 1];
    let Some(last) = self.token_index_at_or_before(span.end - 1) else {
      return;
    };
    let Some(next) = self.tokens.get(last + 1).copied() else {
      return;
    };
    if !next.is_on_new_line() {
      return;
    }
    // https://tc39.es/ecma262/multipage/ecmascript-language-lexical-grammar.html#sec-asi-interesting-cases-in-statement-lists
    if matches!(
      next.kind(),
      Kind::LParen
        | Kind::LBrack
        | Kind::NoSubstitutionTemplate
        | Kind::TemplateHead
        | Kind::Plus
        | Kind::Minus
        | Kind::RegExp
    ) && prev.kind() != Kind::Semicolon
    {
      self.overwrite(span.start, b';');
    }
  }

  /// Adds a semicolon in place of a removed part of an expression, when the
  /// code on the following line would otherwise continue the expression.
  fn fix_asi_in_expr(&mut self, span: Span) {
    let Some(last) = self.token_index_at_or_before(span.end - 1) else {
      return;
    };
    if let Some(next) = self.tokens.get(last + 1)
      && next.is_on_new_line()
      && matches!(
        next.kind(),
        Kind::LParen
          | Kind::LBrack
          | Kind::NoSubstitutionTemplate
          | Kind::TemplateHead
      )
    {
      self.overwrite(span.start, b';');
    }
  }

  /// Strips the modifiers (ex. `public`) between the start of a class member
  /// and its key.
  fn strip_class_modifiers(&mut self, start: u32, key_start: u32) {
    let mut index = self.next_token_index(start);
    let mut pos = start;
    while pos < key_start {
      let Some(token) = self.tokens.get(index).copied() else {
        return;
      };
      pos = token.end();
      index += 1;
      let Some(next) = self.tokens.get(index) else {
        return;
      };
      if next.is_on_new_line() {
        return;
      }
      // the modifier is the key (ex. `public public() {}`)
      let next_kind = next.kind();
      if !next_kind.is_identifier_name()
        && !next_kind.is_number()
        && !matches!(
          next_kind,
          Kind::LBrack
            | Kind::LCurly
            | Kind::Star
            | Kind::Dot3
            | Kind::PrivateIdentifier
            | Kind::Str
        )
      {
        return;
      }
      match token.kind() {
        Kind::Static => {}
        Kind::Readonly
        | Kind::Public
        | Kind::Protected
        | Kind::Private
        | Kind::Override => self.blank(token.span()),
        _ => return,
      }
    }
  }

  /// ```ts
  /// return <T>
  ///   (v: T) => v;
  /// ```
  /// would become a `return` of nothing, so the `(` is moved to the `<`.
  fn fix_asi_in_arrow_expr(&mut self, arrow: &ArrowFunctionExpression<'_>) {
    if arrow.r#async {
      // handled in `visit_arrow_function_expression`
      return;
    }
    let Some(type_parameters) = &arrow.type_parameters else {
      return;
    };
    let Some(l_paren) = self.next_token(type_parameters.span.end) else {
      return;
    };
    debug_assert_eq!(l_paren.kind(), Kind::LParen);
    if self.src[type_parameters.span.start as usize..l_paren.start() as usize]
      .contains(is_line_terminator)
    {
      self.overwrite(l_paren.start(), b' ');
      self.overwrite(type_parameters.span.start, b'(');
    }
  }

  fn fix_asi_in_returned_arrow(&mut self, expr: &Expression<'_>) {
    if let Expression::ArrowFunctionExpression(arrow) = expr {
      self.fix_asi_in_arrow_expr(arrow);
    }
  }

  /// Errors on namespaces declared with the deprecated `module` keyword.
  fn check_module_keyword(&mut self, stmts: &[Statement<'_>]) {
    for stmt in stmts {
      let declaration = match stmt {
        Statement::ExportDeclaration(export) => &export.declaration,
        _ => match stmt.as_declaration() {
          Some(declaration) => declaration,
          None => continue,
        },
      };
      if let Declaration::TSNamespaceDeclaration(namespace) = declaration {
        self.check_namespace_module_keyword(namespace, true);
      }
    }
  }

  fn check_namespace_module_keyword(
    &mut self,
    namespace: &TSNamespaceDeclaration<'_>,
    is_outermost: bool,
  ) {
    match &namespace.body {
      TSNamespaceDeclarationBody::TSModuleBlock(block) => {
        self.check_module_keyword(&block.body);
      }
      // `namespace A.B {}`
      TSNamespaceDeclarationBody::TSNamespaceDeclaration(inner) => {
        self.check_namespace_module_keyword(inner, false);
      }
    }
    if is_outermost && namespace.kind == TSNamespaceDeclarationKind::Module {
      // skip `declare`
      let start = self.tokens[self.next_token_index(namespace.span.start)..]
        .iter()
        .find(|token| token.kind() == Kind::Module)
        .map_or(namespace.span.start, |token| token.start());
      self.error(
        Span::new(start, namespace.id.span.end),
        MODULE_KEYWORD_ERROR,
      );
    }
  }

  fn apply(self) -> String {
    let src = self.src;
    if self.replacements.is_empty() && self.overwrites.is_empty() {
      return src.to_string();
    }
    let mut code = src.as_bytes().to_vec();
    for span in &self.replacements {
      let start = span.start as usize;
      for (i, c) in src[start..span.end as usize].char_indices() {
        let i = start + i;
        match c {
          // https://262.ecma-international.org/#sec-white-space
          '\u{0009}' | '\u{000B}' | '\u{000C}' | '\u{FEFF}' => {}
          // Space_Separator
          '\u{0020}'
          | '\u{00A0}'
          | '\u{1680}'
          | '\u{2000}'..='\u{200A}'
          | '\u{202F}'
          | '\u{205F}'
          | '\u{3000}' => {}
          // https://262.ecma-international.org/#sec-line-terminators
          '\n' | '\r' | '\u{2028}' | '\u{2029}' => {}
          // keep the byte length with a space of the same length
          _ => match c.len_utf8() {
            // space
            1 => code[i] = b' ',
            // no-break space
            2 => code[i..i + 2].copy_from_slice("\u{00A0}".as_bytes()),
            // en space
            3 => code[i..i + 3].copy_from_slice("\u{2002}".as_bytes()),
            // space and zero width no-break space
            _ => code[i..i + 4].copy_from_slice(" \u{FEFF}".as_bytes()),
          },
        }
      }
    }
    for (pos, value) in self.overwrites {
      code[pos as usize] = value;
    }
    match String::from_utf8(code) {
      Ok(code) => code,
      Err(err) => {
        debug_assert!(false, "type stripping produced invalid UTF-8: {err}");
        String::from_utf8_lossy(err.as_bytes()).into_owned()
      }
    }
  }
}

impl<'a> Visit<'a> for TsStrip<'_> {
  fn visit_ts_type(&mut self, _it: &TSType<'a>) {}

  fn visit_ts_type_annotation(&mut self, it: &TSTypeAnnotation<'a>) {
    self.blank(it.span);
  }

  fn visit_ts_type_parameter_declaration(
    &mut self,
    it: &TSTypeParameterDeclaration<'a>,
  ) {
    self.blank(it.span);
  }

  fn visit_ts_type_parameter_instantiation(
    &mut self,
    it: &TSTypeParameterInstantiation<'a>,
  ) {
    self.blank(it.span);
  }

  fn visit_variable_declarator(&mut self, it: &VariableDeclarator<'a>) {
    // `let x!: number`
    if it.definite {
      self.blank_token_after(it.id.span().end, Kind::Bang);
    }
    walk::walk_variable_declarator(self, it);
  }

  fn visit_arrow_function_expression(
    &mut self,
    it: &ArrowFunctionExpression<'a>,
  ) {
    if let Some(type_parameters) = &it.type_parameters {
      self.blank(type_parameters.span);
      // ```ts
      // let f = async <
      //   T
      // >(v: T) => v;
      // ```
      // would become a call of `async`, so the `(` is moved to the `<`.
      if it.r#async
        && type_parameters
          .span
          .source_text(self.src)
          .contains(is_line_terminator)
        && let Some(l_paren) = self.next_token(type_parameters.span.end)
      {
        debug_assert_eq!(l_paren.kind(), Kind::LParen);
        self.overwrite(l_paren.start(), b' ');
        self.overwrite(type_parameters.span.start, b'(');
      }
    }

    if let Some(return_type) = &it.return_type {
      self.blank(return_type.span);
      // ```ts
      // ()
      //   : any =>
      //   1;
      // ```
      // has no line break before the `=>` once stripped by moving the `)`
      // to the end of the return type, which keeps each line's alignment.
      if let (Some(r_paren), Some(arrow)) = (
        self.token_before(return_type.span.start),
        self.next_token(return_type.span.end),
      ) {
        debug_assert_eq!(r_paren.kind(), Kind::RParen);
        debug_assert_eq!(arrow.kind(), Kind::Arrow);
        if self.src[r_paren.start() as usize..arrow.start() as usize]
          .contains(is_line_terminator)
        {
          self.blank(r_paren.span());
          let mut pos = return_type.span.end - 1;
          while !self.src.is_char_boundary(pos as usize) {
            self.overwrite(pos, b' ');
            pos -= 1;
          }
          self.overwrite(pos, b')');
        }
      }
    }

    walk::walk_arrow_function_expression(self, it);
  }

  fn visit_return_statement(&mut self, it: &ReturnStatement<'a>) {
    walk::walk_return_statement(self, it);
    if let Some(argument) = &it.argument {
      self.fix_asi_in_returned_arrow(argument);
    }
  }

  fn visit_yield_expression(&mut self, it: &YieldExpression<'a>) {
    walk::walk_yield_expression(self, it);
    if let Some(argument) = &it.argument {
      self.fix_asi_in_returned_arrow(argument);
    }
  }

  fn visit_throw_statement(&mut self, it: &ThrowStatement<'a>) {
    walk::walk_throw_statement(self, it);
    self.fix_asi_in_returned_arrow(&it.argument);
  }

  fn visit_formal_parameter(&mut self, it: &FormalParameter<'a>) {
    if it.accessibility.is_some() || it.readonly || it.r#override {
      self.error(it.span, PARAMETER_PROPERTY_ERROR);
      return;
    }
    // `a?: string`
    if it.optional {
      let mark = match &it.type_annotation {
        Some(type_annotation) => self.token_before(type_annotation.span.start),
        None => self.next_token(it.pattern.span().end),
      };
      if let Some(mark) = mark {
        debug_assert_eq!(mark.kind(), Kind::Question);
        if mark.kind() == Kind::Question {
          self.blank(mark.span());
        }
      }
    }
    walk::walk_formal_parameter(self, it);
  }

  // `function f(this: Foo, a) {}`
  fn visit_ts_this_parameter(&mut self, it: &TSThisParameter<'a>) {
    self.blank_list_item(it.span);
  }

  fn visit_class(&mut self, it: &Class<'a>) {
    if it.r#abstract {
      let start = it.decorators.last().map_or(it.span.start, |d| d.span.end);
      let index = self.next_token_index(start);
      if let Some(class_index) = self.tokens[index..]
        .iter()
        .position(|token| token.kind() == Kind::Class)
        .map(|i| index + i)
        && let Some(r#abstract) = class_index
          .checked_sub(1)
          .map(|i| self.tokens[i])
          .filter(|token| token.kind() == Kind::Abstract)
      {
        self.blank(r#abstract.span());
      }
    }

    if let (Some(first), Some(last)) =
      (it.implements.first(), it.implements.last())
      && let Some(implements) = self.token_before(first.span.start)
    {
      debug_assert_eq!(implements.kind(), Kind::Implements);
      self.blank(Span::new(implements.start(), last.span.end));
    }

    walk::walk_class(self, it);
  }

  fn visit_method_definition(&mut self, it: &MethodDefinition<'a>) {
    // overloads and abstract methods
    if it.value.body.is_none()
      || it.r#type == MethodDefinitionType::TSAbstractMethodDefinition
    {
      self.blank(it.span);
      return;
    }

    let has_modifier = it.r#override || it.accessibility.is_some();
    // `@foo public m(): void {}`
    let start = it.decorators.last().map_or(it.span.start, |d| d.span.end);
    if has_modifier {
      self.strip_class_modifiers(start, self.key_start(&it.key));
    }
    if it.optional {
      self.blank_token_after(self.key_end(&it.key), Kind::Question);
    }
    // Stripping a modifier before a computed key, a generator or an `in` or
    // `instanceof` key would continue the previous member:
    //
    // `public [foo]()` -> `;      [foo]()`
    // `public *foo()`  -> `;      *foo()`
    // `public in()`    -> `;      in()`
    //
    // which isn't a problem after `static` or decorators.
    if has_modifier
      && !it.r#static
      && it.decorators.is_empty()
      && (is_computed(&it.key)
        || it.value.generator
        || is_in_or_instanceof(&it.key))
    {
      self.overwrite(start, b';');
    }

    walk::walk_method_definition(self, it);
  }

  fn visit_property_definition(&mut self, it: &PropertyDefinition<'a>) {
    if it.declare
      || it.r#type == PropertyDefinitionType::TSAbstractPropertyDefinition
    {
      self.blank(it.span);
      return;
    }

    let has_modifier =
      it.readonly || it.r#override || it.accessibility.is_some();
    let start = it.decorators.last().map_or(it.span.start, |d| d.span.end);
    if has_modifier {
      self.strip_class_modifiers(start, self.key_start(&it.key));
    }
    if it.optional {
      self.blank_token_after(self.key_end(&it.key), Kind::Question);
    }
    if it.definite {
      self.blank_token_after(self.key_end(&it.key), Kind::Bang);
    }

    // `get: number` -> `get;       `, as `get` would otherwise be a getter of
    // the next member
    if it.value.is_none()
      && let PropertyKey::StaticIdentifier(key) = &it.key
      && matches!(key.name.as_str(), "get" | "set" | "static")
      && let Some(type_annotation) = &it.type_annotation
    {
      self.overwrite(type_annotation.span.start, b';');
    }

    // `private [foo]` -> `;       [foo]`
    // `private in`    -> `;       in`
    if !it.r#static
      && has_modifier
      && it.decorators.is_empty()
      && (is_computed(&it.key) || is_in_or_instanceof(&it.key))
    {
      self.overwrite(start, b';');
    }

    walk::walk_property_definition(self, it);
  }

  fn visit_accessor_property(&mut self, it: &AccessorProperty<'a>) {
    if it.r#type == AccessorPropertyType::TSAbstractAccessorProperty {
      self.blank(it.span);
      return;
    }

    let start = it.decorators.last().map_or(it.span.start, |d| d.span.end);
    self.strip_class_modifiers(start, self.key_start(&it.key));
    if it.definite {
      self.blank_token_after(self.key_end(&it.key), Kind::Bang);
    }

    walk::walk_accessor_property(self, it);
  }

  fn visit_ts_index_signature(&mut self, it: &TSIndexSignature<'a>) {
    self.blank(it.span);
  }

  fn visit_declaration(&mut self, it: &Declaration<'a>) {
    if is_ts_declare(it) || is_uninstantiated(it) {
      self.blank(it.span());
      self.fix_asi(it.span());
      return;
    }
    walk::walk_declaration(self, it);
  }

  fn visit_export_declaration(&mut self, it: &ExportDeclaration<'a>) {
    if is_ts_declare(&it.declaration) || is_uninstantiated(&it.declaration) {
      self.blank(it.span);
      self.fix_asi(it.span);
      return;
    }
    walk::walk_export_declaration(self, it);
  }

  fn visit_export_default_declaration(
    &mut self,
    it: &ExportDefaultDeclaration<'a>,
  ) {
    let is_type = match &it.declaration {
      ExportDefaultDeclarationKind::FunctionDeclaration(function) => {
        function.body.is_none()
      }
      ExportDefaultDeclarationKind::TSInterfaceDeclaration(_) => true,
      _ => false,
    };
    if is_type {
      self.blank(it.span);
      self.fix_asi(it.span);
      return;
    }
    walk::walk_export_default_declaration(self, it);
  }

  fn visit_import_declaration(&mut self, it: &ImportDeclaration<'a>) {
    if it.import_kind.is_type() {
      self.blank(it.span);
      self.fix_asi(it.span);
      return;
    }
    for specifier in it.specifiers.iter().flatten() {
      if let ImportDeclarationSpecifier::ImportSpecifier(specifier) = specifier
        && specifier.import_kind.is_type()
      {
        self.blank_list_item(specifier.span);
      }
    }
  }

  fn visit_export_named_declaration(
    &mut self,
    it: &ExportNamedDeclaration<'a>,
  ) {
    self.strip_export_specifiers(it.span, it.export_kind, &it.specifiers);
  }

  fn visit_export_from_declaration(&mut self, it: &ExportFromDeclaration<'a>) {
    self.strip_export_specifiers(it.span, it.export_kind, &it.specifiers);
  }

  fn visit_export_all_declaration(&mut self, it: &ExportAllDeclaration<'a>) {
    if it.export_kind.is_type() {
      self.blank(it.span);
      self.fix_asi(it.span);
    }
  }

  // `export as namespace Foo;`
  fn visit_ts_namespace_export_declaration(
    &mut self,
    it: &TSNamespaceExportDeclaration<'a>,
  ) {
    self.blank(it.span);
    self.fix_asi(it.span);
  }

  fn visit_ts_export_assignment(&mut self, it: &TSExportAssignment<'a>) {
    self.error(it.span, EXPORT_ASSIGNMENT_ERROR);
  }

  fn visit_ts_import_equals_declaration(
    &mut self,
    it: &TSImportEqualsDeclaration<'a>,
  ) {
    if it.import_kind.is_type() {
      self.blank(it.span);
      self.fix_asi(it.span);
    } else {
      self.error(it.span, IMPORT_EQUALS_ERROR);
    }
  }

  fn visit_ts_enum_declaration(&mut self, it: &TSEnumDeclaration<'a>) {
    self.error(it.span, ENUM_ERROR);
  }

  fn visit_ts_namespace_declaration(
    &mut self,
    it: &TSNamespaceDeclaration<'a>,
  ) {
    self.error(it.span, NAMESPACE_ERROR);
  }

  fn visit_ts_global_declaration(&mut self, it: &TSGlobalDeclaration<'a>) {
    self.error(it.span, NAMESPACE_ERROR);
  }

  fn visit_ts_as_expression(&mut self, it: &TSAsExpression<'a>) {
    self.strip_after_expression(it.span, &it.expression);
    self.visit_expression(&it.expression);
  }

  fn visit_ts_satisfies_expression(&mut self, it: &TSSatisfiesExpression<'a>) {
    self.strip_after_expression(it.span, &it.expression);
    self.visit_expression(&it.expression);
  }

  fn visit_ts_non_null_expression(&mut self, it: &TSNonNullExpression<'a>) {
    self.blank(Span::new(it.span.end - 1, it.span.end));
    self.visit_expression(&it.expression);
  }

  fn visit_ts_instantiation_expression(
    &mut self,
    it: &TSInstantiationExpression<'a>,
  ) {
    self.blank(Span::new(it.expression.span().end, it.span.end));
    self.visit_expression(&it.expression);
  }

  /// Not stripped because it's not safe, see
  /// https://github.com/swc-project/swc/issues/9295
  fn visit_ts_type_assertion(&mut self, it: &TSTypeAssertion<'a>) {
    self.error(it.span, TYPE_ASSERTION_ERROR);
    self.visit_expression(&it.expression);
  }

  fn visit_if_statement(&mut self, it: &IfStatement<'a>) {
    walk::walk_if_statement(self, it);
    self.keep_removed_body(&it.consequent);
    if let Some(alternate) = &it.alternate {
      self.keep_removed_body(alternate);
    }
  }

  fn visit_for_statement(&mut self, it: &ForStatement<'a>) {
    walk::walk_for_statement(self, it);
    self.keep_removed_body(&it.body);
  }

  fn visit_for_in_statement(&mut self, it: &ForInStatement<'a>) {
    walk::walk_for_in_statement(self, it);
    self.keep_removed_body(&it.body);
  }

  fn visit_for_of_statement(&mut self, it: &ForOfStatement<'a>) {
    walk::walk_for_of_statement(self, it);
    self.keep_removed_body(&it.body);
  }

  fn visit_while_statement(&mut self, it: &WhileStatement<'a>) {
    walk::walk_while_statement(self, it);
    self.keep_removed_body(&it.body);
  }

  fn visit_do_while_statement(&mut self, it: &DoWhileStatement<'a>) {
    walk::walk_do_while_statement(self, it);
    self.keep_removed_body(&it.body);
  }
}

impl TsStrip<'_> {
  /// Strips the `as T` or `satisfies T` of an expression.
  fn strip_after_expression(&mut self, span: Span, expression: &Expression) {
    let expression_end = expression.span().end;
    self.blank(Span::new(expression_end, span.end));
    if let Some(keyword) = self.next_token(expression_end) {
      self.fix_asi_in_expr(Span::new(keyword.start(), span.end));
    }
  }

  fn strip_export_specifiers(
    &mut self,
    span: Span,
    export_kind: ImportOrExportKind,
    specifiers: &[ExportSpecifier<'_>],
  ) {
    if export_kind.is_type() {
      self.blank(span);
      self.fix_asi(span);
      return;
    }
    for specifier in specifiers {
      if specifier.export_kind.is_type() {
        self.blank_list_item(specifier.span);
      }
    }
  }

  /// `if (a) type A = 1;` -> `if (a) ;               `
  fn keep_removed_body(&mut self, body: &Statement<'_>) {
    if body.as_declaration().is_some_and(is_ts_declare) {
      self.overwrite(body.span().start, b';');
    }
  }
}

fn is_line_terminator(c: char) -> bool {
  matches!(c, '\n' | '\r' | '\u{2028}' | '\u{2029}')
}

fn is_computed(key: &PropertyKey<'_>) -> bool {
  !matches!(
    key,
    PropertyKey::StaticIdentifier(_)
      | PropertyKey::StaticStringLiteral(_)
      | PropertyKey::StaticNumericLiteral(_)
      | PropertyKey::StaticBigIntLiteral(_)
      | PropertyKey::PrivateIdentifier(_)
  )
}

fn is_in_or_instanceof(key: &PropertyKey<'_>) -> bool {
  matches!(
    key,
    PropertyKey::StaticIdentifier(key)
      if matches!(key.name.as_str(), "in" | "instanceof")
  )
}

/// Whether the declaration only exists for type checking.
fn is_ts_declare(declaration: &Declaration<'_>) -> bool {
  match declaration {
    Declaration::TSTypeAliasDeclaration(_)
    | Declaration::TSInterfaceDeclaration(_)
    | Declaration::TSExternalModuleDeclaration(_) => true,
    Declaration::TSNamespaceDeclaration(namespace) => namespace.declare,
    Declaration::TSGlobalDeclaration(global) => global.declare,
    Declaration::TSEnumDeclaration(r#enum) => r#enum.declare,
    Declaration::VariableDeclaration(var) => var.declare,
    Declaration::ClassDeclaration(class) => class.declare,
    // an overload
    Declaration::FunctionDeclaration(function) => {
      function.declare || function.body.is_none()
    }
    Declaration::TSImportEqualsDeclaration(_) => false,
  }
}

/// Whether the declaration is a type or a namespace that only has types.
fn is_uninstantiated(declaration: &Declaration<'_>) -> bool {
  match declaration {
    Declaration::TSTypeAliasDeclaration(_)
    | Declaration::TSInterfaceDeclaration(_) => true,
    Declaration::TSNamespaceDeclaration(namespace) => {
      is_namespace_uninstantiated(namespace)
    }
    Declaration::TSGlobalDeclaration(global) => {
      is_block_uninstantiated(&global.body)
    }
    _ => false,
  }
}

fn is_namespace_uninstantiated(namespace: &TSNamespaceDeclaration<'_>) -> bool {
  match &namespace.body {
    TSNamespaceDeclarationBody::TSModuleBlock(block) => {
      is_block_uninstantiated(block)
    }
    TSNamespaceDeclarationBody::TSNamespaceDeclaration(inner) => {
      is_namespace_uninstantiated(inner)
    }
  }
}

fn is_block_uninstantiated(block: &TSModuleBlock<'_>) -> bool {
  block.body.iter().all(|stmt| match stmt {
    Statement::ExportDeclaration(export) => {
      is_uninstantiated(&export.declaration)
    }
    _ => stmt.as_declaration().is_some_and(is_uninstantiated),
  })
}

#[cfg(test)]
mod tests {
  use super::*;

  fn strip(code: &str) -> Result<String, TypeStripError> {
    type_strip(
      &Url::parse("file:///test.ts").unwrap(),
      code.to_string(),
      TypeStripOptions { module: None },
    )
  }

  #[test]
  fn test_type_strip_basic_types() {
    let code = "const x: number = 5;";
    let result = strip(code).unwrap();
    assert_eq!(result, "const x         = 5;");
  }

  #[test]
  fn test_type_strip_function_types() {
    let code = "function foo(a: string, b: number): boolean { return true; }";
    let result = strip(code).unwrap();
    assert_eq!(
      result,
      "function foo(a        , b        )          { return true; }"
    );
  }

  #[test]
  fn test_type_strip_interface() {
    let code = "interface Person {\n  name: string;\n  age: number;\n}\nconst p: Person = { name: \"Alice\", age: 30 };";
    let result = strip(code).unwrap();
    assert_eq!(
      result,
      "                  \n               \n              \n \nconst p         = { name: \"Alice\", age: 30 };"
    );
  }

  #[test]
  fn test_type_strip_type_alias() {
    let code = "type MyType = string | number;\nconst x: MyType = \"hello\";";
    let result = strip(code).unwrap();
    assert_eq!(
      result,
      "                              \nconst x         = \"hello\";"
    );
  }

  #[test]
  fn test_type_strip_generics() {
    let code = "function identity<T>(arg: T): T { return arg; }";
    let result = strip(code).unwrap();
    assert_eq!(result, "function identity   (arg   )    { return arg; }");
  }

  #[test]
  fn test_type_strip_class() {
    let code = "class MyClass {\n  private x: number;\n  constructor(x: number) {\n    this.x = x;\n  }\n  getValue(): number {\n    return this.x;\n  }\n}";
    let result = strip(code).unwrap();
    assert_eq!(
      result,
      "class MyClass {\n          x        ;\n  constructor(x        ) {\n    this.x = x;\n  }\n  getValue()         {\n    return this.x;\n  }\n}"
    );
  }

  #[test]
  fn test_type_strip_arrow_function() {
    let code =
      "const fn = (a: string, b: number): string => { return a + b; };";
    let result = strip(code).unwrap();
    assert_eq!(
      result,
      "const fn = (a        , b        )         => { return a + b; };"
    );
  }

  #[test]
  fn test_type_strip_enum() {
    let code =
      "enum Color {\n  Red,\n  Green,\n  Blue\n}\nconst c: Color = Color.Red;";
    let result = strip(code);
    // Enums are not supported in strip-only mode
    assert!(result.is_err());
  }

  #[test]
  fn test_type_strip_as_assertion() {
    let code = "const x = \"hello\" as string;";
    let result = strip(code).unwrap();
    assert_eq!(result, "const x = \"hello\"          ;");
  }

  #[test]
  fn test_type_strip_non_null_assertion() {
    let code = "const x = value!;";
    let result = strip(code).unwrap();
    assert_eq!(result, "const x = value ;");
  }

  #[test]
  fn test_type_strip_import_type() {
    let code = "import type { MyType } from \"./types\";";
    let result = strip(code).unwrap();
    assert_eq!(result, "                                      ");
  }

  #[test]
  fn test_type_strip_preserves_runtime_code() {
    let code = "const x: number = 5;\nconsole.log(x);\nfunction add(a: number, b: number): number {\n  return a + b;\n}\nadd(1, 2);";
    let result = strip(code).unwrap();
    assert_eq!(
      result,
      "const x         = 5;\nconsole.log(x);\nfunction add(a        , b        )         {\n  return a + b;\n}\nadd(1, 2);"
    );
  }

  #[test]
  fn test_type_strip_optional_params() {
    let code = "function foo(a?: string, b?: number) { return a; }";
    let result = strip(code).unwrap();
    assert_eq!(result, "function foo(a         , b         ) { return a; }");
  }

  #[test]
  fn test_type_strip_module_option() {
    let code = "const x: number = 5;";
    let result = type_strip(
      &Url::parse("file:///test.ts").unwrap(),
      code.to_string(),
      TypeStripOptions { module: Some(true) },
    )
    .unwrap();
    assert_eq!(result, "const x         = 5;");
  }

  #[test]
  fn test_type_strip_syntax_error() {
    let code = "const x: = 5;";
    let result = strip(code);
    assert!(result.is_err());
  }

  #[test]
  fn test_type_strip_empty_code() {
    let code = "";
    let result = strip(code).unwrap();
    assert_eq!(result, "");
  }

  #[test]
  fn test_type_strip_namespace() {
    let code = "namespace MyNamespace {\n  export const x: number = 5;\n}";
    let result = strip(code);
    // This should error due to deprecated_ts_module_as_error being true
    assert!(result.is_err());
  }

  #[track_caller]
  fn assert_strip(code: &str, expected: &str) {
    assert_eq!(strip(code).unwrap(), expected);
  }

  #[track_caller]
  fn assert_unsupported(code: &str, expected_message: &str) {
    match strip(code) {
      Err(TypeStripError::UnsupportedSyntax(err)) => {
        assert_eq!(err.0.len(), 1);
        assert_eq!(err.0[0].message(), expected_message);
      }
      result => panic!("expected unsupported syntax, got {result:?}"),
    }
  }

  #[test]
  fn test_type_strip_syntax_error_has_diagnostics() {
    let Err(TypeStripError::InvalidSyntax(err)) = strip("const x: = 5;") else {
      panic!("expected a syntax error");
    };
    assert_eq!(err.0.len(), 1);
    assert_eq!(err.0[0].display_position().column_number, 10);
  }

  #[test]
  fn test_type_strip_unsupported_syntax() {
    assert_unsupported("enum E { A }", ENUM_ERROR);
    assert_unsupported("namespace N { export const x = 1; }", NAMESPACE_ERROR);
    assert_unsupported("module M {}", MODULE_KEYWORD_ERROR);
    assert_unsupported("declare module M {}", MODULE_KEYWORD_ERROR);
    assert_unsupported(
      "class P { constructor(public x: number) {} }",
      PARAMETER_PROPERTY_ERROR,
    );
    assert_unsupported("import A = require(\"a\");", IMPORT_EQUALS_ERROR);
    assert_unsupported("export = foo;", EXPORT_ASSIGNMENT_ERROR);
    assert_unsupported("const x = <any>y;", TYPE_ASSERTION_ERROR);
  }

  #[test]
  fn test_type_strip_declarations() {
    assert_strip(
      concat!(
        "declare const a: number;\n",
        "declare module \"foo\" {}\n",
        "declare global { interface Window {} }\n",
        "namespace N { export type X = 1; }\n",
        "declare enum E { A }\n",
        "function over(a: string): void;\n",
        "function over(a) {}\n",
        "export default interface J {}\n",
        "import type B = require(\"b\");\n",
        "export type * from \"y\";",
      ),
      concat!(
        "                        \n",
        "                       \n",
        "                                      \n",
        "                                  \n",
        "                    \n",
        "                               \n",
        "function over(a) {}\n",
        "                             \n",
        "                             \n",
        "                       ",
      ),
    );
  }

  #[test]
  fn test_type_strip_class_members() {
    assert_strip(
      concat!(
        "abstract class A<T> extends B<T> implements C, D<T> {\n",
        "  public [foo]() {}\n",
        "  private *gen() {}\n",
        "  public in() {}\n",
        "  readonly x = 1;\n",
        "  get: number;\n",
        "  declare d: string;\n",
        "  abstract m(): void;\n",
        "  m2(): void;\n",
        "  m2() {}\n",
        "  [key: string]: any;\n",
        "  y?: number;\n",
        "  z!: number;\n",
        "  override o() {}\n",
        "  public accessor acc = 1;\n",
        "  #p?: number;\n",
        "}",
      ),
      concat!(
        "         class A    extends B                       {\n",
        "  ;      [foo]() {}\n",
        "  ;       *gen() {}\n",
        "  ;      in() {}\n",
        "           x = 1;\n",
        "  get;       ;\n",
        "                    \n",
        "                     \n",
        "             \n",
        "  m2() {}\n",
        "                     \n",
        "  y         ;\n",
        "  z         ;\n",
        "           o() {}\n",
        "         accessor acc = 1;\n",
        "  #p         ;\n",
        "}",
      ),
    );
  }

  #[test]
  fn test_type_strip_specifiers_and_this_params() {
    assert_strip(
      concat!(
        "import { type A, b, type C } from \"x\";\n",
        "export { type A, b };\n",
        "function f(this: Foo, a: number) {}\n",
        "const o = { get y(this: Foo) { return 1 } };",
      ),
      concat!(
        "import {         b,        } from \"x\";\n",
        "export {         b };\n",
        "function f(           a        ) {}\n",
        "const o = { get y(         ) { return 1 } };",
      ),
    );
  }

  #[test]
  fn test_type_strip_expressions() {
    assert_strip(
      "let x!: number;\nconst y = f<string>;\nnew Map<string, number>();\nconst z = {} as const satisfies object;",
      "let x         ;\nconst y = f        ;\nnew Map                ();\nconst z = {}                          ;",
    );
  }

  #[test]
  fn test_type_strip_keeps_statements_apart() {
    // the following line would continue the previous statement
    assert_strip("let x\ntype A = 1\n(foo)", "let x\n;         \n(foo)");
    assert_strip(
      "let a = b\ninterface X {}\n[1]",
      "let a = b\n;             \n[1]",
    );
    assert_strip("let a = b as any\n(foo)", "let a = b ;     \n(foo)");
    assert_strip("let a = b satisfies T\n`x`", "let a = b ;          \n`x`");
    assert_strip("if (a) type A = 1;", "if (a) ;          ");
    assert_strip("label: interface X {}", "label:               ");
  }

  #[test]
  fn test_type_strip_arrow_functions() {
    // `return` followed by a line break returns nothing
    assert_strip(
      "function f() {\n  return <T>\n    (v: T) => v;\n}",
      "function f() {\n  return (  \n     v   ) => v;\n}",
    );
    // `async` followed by a line break isn't an async arrow function
    assert_strip(
      "let f = async <\n  T\n>(v: T) => v;",
      "let f = async (\n   \n  v   ) => v;",
    );
    // a line break before `=>` is invalid
    assert_strip(
      "let g = ()\n  : any =>\n  1;",
      "let g = ( \n      ) =>\n  1;",
    );
    assert_strip("let h = (): é => 1;", "let h = ()  \u{00A0} => 1;");
  }

  #[test]
  fn test_type_strip_keeps_byte_length() {
    // `é` is replaced by a no-break space, which is also 2 bytes
    assert_strip("let a: é = 1;", "let a  \u{00A0} = 1;");
  }

  #[test]
  fn test_type_strip_removes_bom() {
    assert_strip("\u{FEFF}const x: number = 1;", "const x         = 1;");
  }

  #[test]
  fn test_type_strip_accepts_recoverable_errors() {
    // swc accepted these
    assert_strip(
      "function f(a?: number = 1) {}",
      "function f(a          = 1) {}",
    );
  }

  #[test]
  fn test_type_strip_script() {
    let code = "import x from \"y\";";
    let result = type_strip(
      &Url::parse("file:///test.ts").unwrap(),
      code.to_string(),
      TypeStripOptions {
        module: Some(false),
      },
    );
    assert!(matches!(result, Err(TypeStripError::InvalidSyntax(_))));
  }
}
