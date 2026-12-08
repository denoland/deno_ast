// Copyright 2018-2024 the Deno authors. All rights reserved. MIT license.

use std::sync::Arc;

use oxc::allocator::Allocator;
use oxc::ast::ast::*;
use oxc::ast_visit::Visit;
use oxc::ast_visit::walk;
use oxc::diagnostics::OxcDiagnostic;
use oxc::parser::{ParseOptions, Parser};
use oxc::span::GetSpan;
use oxc::span::SourceType;

use crate::MediaType;
use crate::ModuleSpecifier;
use crate::ParseDiagnostic;
use crate::ParseDiagnostics;
use crate::ParsedSource;
use crate::SourceTextInfo;

/// Parameters for parsing.
pub struct ParseParams {
  /// Specifier of the source text.
  pub specifier: ModuleSpecifier,
  /// Source text.
  pub text: Arc<str>,
  /// Media type of the source text.
  pub media_type: MediaType,
  /// Whether to capture tokens or not.
  pub capture_tokens: bool,
  /// Whether to apply scope analysis.
  pub scope_analysis: bool,
  /// Source type override. If `None`, will be derived from media type.
  pub maybe_source_type: Option<SourceType>,
}

/// Parses the provided information attempting to figure out if the provided
/// text is for a script or a module.
pub fn parse_program<'a>(
  allocator: &'a Allocator,
  params: ParseParams,
) -> Result<ParsedSource<'a>, ParseDiagnostic> {
  parse(allocator, params, None)
}

/// Parses the provided information to a module.
pub fn parse_module<'a>(
  allocator: &'a Allocator,
  params: ParseParams,
) -> Result<ParsedSource<'a>, ParseDiagnostic> {
  parse(allocator, params, Some(true))
}

/// Parses the provided information to a script.
pub fn parse_script<'a>(
  allocator: &'a Allocator,
  params: ParseParams,
) -> Result<ParsedSource<'a>, ParseDiagnostic> {
  parse(allocator, params, Some(false))
}

fn parse<'a>(
  allocator: &'a Allocator,
  params: ParseParams,
  force_module: Option<bool>,
) -> Result<ParsedSource<'a>, ParseDiagnostic> {
  let source = strip_bom_from_arc(params.text, /* panic in debug */ true);
  let specifier = params.specifier;
  let media_type = params.media_type;

  let source_type = params
    .maybe_source_type
    .unwrap_or_else(|| get_source_type(media_type));

  // Apply force_module override
  let source_type = match force_module {
    Some(true) => source_type.with_module(true),
    Some(false) => source_type.with_script(true),
    None => {
      // Refine based on media type
      match media_type {
        MediaType::Cjs => source_type.with_script(true),
        MediaType::Cts => {
          // cts files can contain module declarations like
          // `import x = require("./x.ts");`, so parse as module
          source_type.with_module(true)
        }
        MediaType::Mjs | MediaType::Mts => source_type.with_module(true),
        _ => source_type,
      }
    }
  };

  let parse_options = ParseOptions {
    parse_regular_expression: false,
    // like swc, allow a top-level `return` in JavaScript (ex. CommonJS)
    allow_return_outside_function: !source_type.is_typescript(),
    ..Default::default()
  };

  // Allocate source text in the arena so it lives for 'a
  let source_in_arena = allocator.alloc_str(source.as_ref());

  let parse_text = |text: &'a str, source_type: SourceType| {
    let parser =
      Parser::new(allocator, text, source_type).with_options(parse_options);
    // oxc only collects tokens when the parser is configured with the tokens config.
    if params.capture_tokens {
      parser
        .with_config(oxc::parser::config::TokensParserConfig)
        .parse()
    } else {
      parser.parse()
    }
  };
  let run_parser = |source_type: SourceType| {
    parse_recovering_unterminated_strings(allocator, source_in_arena, |text| {
      parse_text(text, source_type)
    })
  };
  let (mut ret, mut recovered) = run_parser(source_type);

  // An ambiguous source without `import`/`export` resolves to a script, but
  // some syntax is only valid in a module without making the source one in
  // oxc (ex. a top-level `for await`). swc accepted these, so when the source
  // only fails as a script, parse it as a module instead.
  if source_type.is_unambiguous()
    && ret.program.source_type.is_script()
    && (ret.fatal_error || !ret.diagnostics.is_empty())
  {
    let (module_ret, module_recovered) =
      run_parser(source_type.with_module(true));
    let score = |ret: &oxc::parser::ParserReturn, recovered: &[_]| {
      (ret.fatal_error, ret.diagnostics.len() + recovered.len())
    };
    if score(&module_ret, &module_recovered) < score(&ret, &recovered) {
      (ret, recovered) = (module_ret, module_recovered);
    }
  }

  label_binary_file_diagnostics(
    &mut ret.diagnostics,
    source_in_arena,
    ret.program.source_type,
  );

  let source_text_info = || SourceTextInfo::new(source.clone());

  // Check for fatal parse errors
  if ret.fatal_error {
    // a later error after recovering from an unterminated string; report the
    // first error, like swc
    let first_error = recovered.into_iter().next().or_else(|| {
      ret
        .diagnostics
        .into_iter()
        .find(|d| !is_ignored_diagnostic(d))
    });
    if let Some(error) = first_error {
      return Err(ParseDiagnostic::from_oxc_diagnostic(
        error,
        &specifier,
        source_text_info(),
      ));
    }
    return Err(ParseDiagnostic::from_message(
      "Parser panicked".to_string(),
      &specifier,
      source_text_info(),
      oxc::span::Span::new(0, 0),
    ));
  }

  // When the lexer hits a character it cannot lex (e.g. a Markdown file),
  // oxc stops parsing, reports the lexer error as a regular diagnostic and
  // leaves `fatal_error` unset, returning whatever was parsed so far. Treat an
  // incomplete parse as a parse error, like swc did.
  if !ret.diagnostics.is_empty()
    && let Some(unparsed_start) =
      unparsed_source_start(&ret.program, source_in_arena)
  {
    let mut diagnostics = ret.diagnostics.into_iter().collect::<Vec<_>>();
    let index = diagnostics
      .iter()
      .position(|d| {
        d.labels
          .iter()
          .any(|label| label.offset() >= unparsed_start)
      })
      .unwrap_or(0);
    return Err(ParseDiagnostic::from_oxc_diagnostic(
      diagnostics.swap_remove(index),
      &specifier,
      source_text_info(),
    ));
  }

  // A script (e.g. a CommonJS module) cannot use `import`/`export` statements.
  // OXC parses these without erroring but records `has_module_syntax`, so
  // surface the error here rather than silently accepting the module syntax.
  // `import.meta` also counts as module syntax, but oxc reports it itself.
  if source_type.is_script()
    && ret.module_record.has_module_syntax
    && let Some(span) = first_module_decl_span(&ret.program)
  {
    return Err(ParseDiagnostic::from_message(
      "'import', and 'export' cannot be used outside of module code"
        .to_string(),
      &specifier,
      source_text_info(),
      span,
    ));
  }

  let mut diagnostics = Vec::new();
  if !recovered.is_empty() || !ret.diagnostics.is_empty() {
    let source_text_info = source_text_info();
    diagnostics.extend(
      recovered
        .into_iter()
        .chain(ret.diagnostics)
        .filter(|err| !is_ignored_diagnostic(err))
        .map(|err| {
          let fatal = !is_non_fatal_diagnostic(&err, &ret.program);
          let diagnostic = ParseDiagnostic::from_oxc_diagnostic(
            err,
            &specifier,
            source_text_info.clone(),
          );
          if fatal {
            diagnostic
          } else {
            diagnostic.into_non_fatal()
          }
        }),
    );
  }
  let diagnostics = ParseDiagnostics {
    diagnostics,
    script_module_diagnostics: Vec::new(),
  };

  // Run semantic analysis to assign scope-aware symbol/reference ids. This is
  // the oxc equivalent of swc's resolver pass and is what lets consumers
  // distinguish same-named identifiers in different scopes.
  let scoping = if params.scope_analysis {
    let semantic_ret =
      oxc::semantic::SemanticBuilder::new().build(&ret.program);
    Some(semantic_ret.semantic.into_scoping())
  } else {
    None
  };

  Ok(ParsedSource {
    specifier,
    media_type,
    text: source,
    source_text_info: Default::default(),
    program: ret.program,
    module_record: ret.module_record,
    tokens: ret.tokens,
    diagnostics,
    scoping,
  })
}

/// Returns the offset of the first non-whitespace character after everything
/// the parser consumed (statements, directives, the hashbang and comments), or
/// `None` when the whole source was parsed. A successful parse covers the
/// whole source, so trailing non-trivia means the parser stopped early.
fn unparsed_source_start(
  program: &oxc::ast::ast::Program,
  source: &str,
) -> Option<u32> {
  use oxc::span::GetSpan;
  let parsed_end = program
    .body
    .last()
    .map(|stmt| stmt.span().end)
    .into_iter()
    .chain(program.directives.last().map(|d| d.span.end))
    .chain(program.hashbang.as_ref().map(|h| h.span.end))
    .chain(program.comments.last().map(|c| c.span.end))
    .max()
    .unwrap_or(0);
  let rest = source.get(parsed_end as usize..)?;
  rest
    .char_indices()
    .find(|(_, c)| !c.is_whitespace() && *c != '\u{FEFF}')
    .map(|(i, _)| parsed_end + i as u32)
}

/// Finds the span of the first `import`/`export` statement in a program, used
/// to point at module syntax that appears in a script.
pub(crate) fn first_module_decl_span(
  program: &oxc::ast::ast::Program,
) -> Option<oxc::span::Span> {
  use oxc::span::GetSpan;
  program
    .body
    .iter()
    .find_map(|stmt| stmt.as_module_declaration().map(GetSpan::span))
}

/// oxc reports a U+FFFD (what invalid UTF-8 is decoded to) outside of a
/// string or comment as "File appears to be binary." without a position.
/// Point it at the character, like swc did.
pub(crate) fn label_binary_file_diagnostics(
  diagnostics: &mut [OxcDiagnostic],
  source_text: &str,
  source_type: SourceType,
) {
  fn is_unlabeled_binary_file(diagnostic: &OxcDiagnostic) -> bool {
    diagnostic.labels.is_empty()
      && diagnostic.code.scope.as_deref() == Some("TS")
      && diagnostic.code.number.as_deref() == Some("1490")
  }

  if !diagnostics.iter().any(is_unlabeled_binary_file) {
    return;
  }
  let Some(position) = binary_char_position(source_text, source_type) else {
    return;
  };
  let span = oxc::span::Span::sized(position, '\u{FFFD}'.len_utf8() as u32);
  for diagnostic in diagnostics.iter_mut() {
    if is_unlabeled_binary_file(diagnostic) {
      *diagnostic = diagnostic.clone().with_label(span);
    }
  }
}

/// The position of the first U+FFFD that isn't in a comment or literal,
/// which is where the lexer stopped.
fn binary_char_position(
  source_text: &str,
  source_type: SourceType,
) -> Option<u32> {
  use oxc::ast::ast::*;
  use oxc::ast_visit::Visit;
  use oxc::span::Span;

  #[derive(Default)]
  struct LiteralSpans(Vec<Span>);
  impl<'a> Visit<'a> for LiteralSpans {
    fn visit_string_literal(&mut self, it: &StringLiteral<'a>) {
      self.0.push(it.span);
    }
    fn visit_template_element(&mut self, it: &TemplateElement<'a>) {
      self.0.push(it.span);
    }
    fn visit_reg_exp_literal(&mut self, it: &RegExpLiteral<'a>) {
      self.0.push(it.span);
    }
    fn visit_jsx_text(&mut self, it: &JSXText<'a>) {
      self.0.push(it.span);
    }
    fn visit_hashbang(&mut self, it: &Hashbang<'a>) {
      self.0.push(it.span);
    }
  }

  // The lexer stops at the character, so parse the text with each one
  // replaced by a character of the same length to find the literals and
  // comments: an identifier, which keeps an expression, or a space, which
  // keeps the code between two tokens.
  for replacement in ["\u{3042}", "\u{2002}"] {
    debug_assert_eq!(replacement.len(), '\u{FFFD}'.len_utf8());
    let allocator = Allocator::default();
    let text =
      allocator.alloc_str(&source_text.replace('\u{FFFD}', replacement));
    let ret = Parser::new(&allocator, text, source_type)
      .with_options(ParseOptions {
        parse_regular_expression: false,
        ..Default::default()
      })
      .parse();
    if ret.fatal_error {
      continue;
    }
    let mut literals = LiteralSpans::default();
    literals.visit_program(&ret.program);
    let mut skipped = literals.0;
    skipped.extend(ret.program.comments.iter().map(|comment| comment.span));
    return source_text
      .match_indices('\u{FFFD}')
      .map(|(index, _)| index as u32)
      .find(|&index| {
        !skipped
          .iter()
          .any(|span| span.start <= index && index < span.end)
      });
  }
  source_text.find('\u{FFFD}').map(|index| index as u32)
}

/// The most unterminated strings to recover from in one source.
const MAX_UNTERMINATED_STRING_RECOVERIES: usize = 16;

/// Parses `text`, recovering from unterminated string literals like swc did.
///
/// swc ended an unterminated string at the end of its line (or of the text),
/// reported an error and kept parsing, so tools like `deno lint` could report
/// it alongside other diagnostics. oxc stops at the first one. To recover, the string's last
/// character is overwritten with its quote (padded with spaces when the
/// character is wider) and the text is reparsed. This keeps every byte offset
/// and line the same, so spans still point into the original text. Only the
/// recovered string's value differs, and the error is reported as fatal, so
/// the source can't be emitted.
///
/// Returns the parse of the patched text, with the unterminated string errors
/// it recovered from.
fn parse_recovering_unterminated_strings<'a>(
  allocator: &'a Allocator,
  text: &'a str,
  parse: impl Fn(&'a str) -> oxc::parser::ParserReturn<'a>,
) -> (oxc::parser::ParserReturn<'a>, Vec<OxcDiagnostic>) {
  let mut text = text;
  let mut recovered = Vec::new();
  let mut recovered_quotes = Vec::new();
  loop {
    let ret = parse(text);
    if !ret.fatal_error || recovered.len() >= MAX_UNTERMINATED_STRING_RECOVERIES
    {
      return (ret, recovered);
    }
    let Some((quote_offset, line_break_offset)) = ret
      .diagnostics
      .iter()
      .find_map(|d| unterminated_string_end(d, text))
      // the patch didn't terminate it (ex. the new quote was escaped)
      .filter(|(quote_offset, _)| !recovered_quotes.contains(quote_offset))
    else {
      return (ret, recovered);
    };
    let Some((last_char_offset, last_char)) = text
      [quote_offset + 1..line_break_offset]
      .char_indices()
      .next_back()
    else {
      // an empty unterminated string has no character to overwrite
      return (ret, recovered);
    };
    let last_char_offset = quote_offset + 1 + last_char_offset;
    // blank out backslashes that would escape the new quote
    let mut patch_start = last_char_offset;
    while patch_start > quote_offset + 1
      && text.as_bytes()[patch_start - 1] == b'\\'
    {
      patch_start -= 1;
    }
    let mut patched = String::with_capacity(text.len());
    patched.push_str(&text[..patch_start]);
    patched.extend(std::iter::repeat_n(' ', last_char_offset - patch_start));
    patched.push_str(&text[quote_offset..quote_offset + 1]);
    patched.extend(std::iter::repeat_n(' ', last_char.len_utf8() - 1));
    patched.push_str(&text[last_char_offset + last_char.len_utf8()..]);
    text = allocator.alloc_str(&patched);
    recovered_quotes.push(quote_offset);
    // like swc, point at the string without the line break
    let span =
      oxc::span::Span::new(quote_offset as u32, line_break_offset as u32);
    recovered
      .push(OxcDiagnostic::error("Unterminated string").with_label(span));
  }
}

/// If the diagnostic is for a string literal that a line break or the end of
/// the text left unterminated, returns the offsets of its opening quote and of
/// the line break (or the end of the text).
fn unterminated_string_end(
  diagnostic: &OxcDiagnostic,
  text: &str,
) -> Option<(usize, usize)> {
  if diagnostic.message != "Unterminated string" {
    return None;
  }
  let label = diagnostic.labels.first()?;
  let bytes = text.as_bytes();
  let quote_offset = label.offset() as usize;
  if !matches!(bytes.get(quote_offset), Some(b'"' | b'\'')) {
    return None;
  }
  let label_end = label.offset() as usize + label.len() as usize;
  let line_break_offset = label_end.checked_sub(1)?;
  if matches!(bytes.get(line_break_offset), Some(b'\n' | b'\r')) {
    Some((quote_offset, line_break_offset))
  } else if label_end == bytes.len() {
    // like swc, also end a string that is unterminated at the end of the text
    // (ex. while typing an import specifier in an editor)
    Some((quote_offset, label_end))
  } else {
    None
  }
}

/// Diagnostics oxc reports that swc didn't, and that don't affect emit.
pub(crate) fn is_ignored_diagnostic(diagnostic: &OxcDiagnostic) -> bool {
  diagnostic.code.scope.as_deref() == Some("TS")
    && matches!(
      diagnostic.code.number.as_deref(),
      // Statements are not allowed in ambient contexts.
      Some("1036")
      // Initializers are not allowed in ambient contexts.
        | Some("1039")
        // 'using' declarations are not allowed in ambient contexts.
        | Some("1545")
        // 'await using' declarations are not allowed in ambient contexts.
        | Some("1546")
    )
}

/// Errors swc recovered from that don't prevent transpiling.
pub(crate) fn is_non_fatal_diagnostic(
  diagnostic: &OxcDiagnostic,
  program: &Program<'_>,
) -> bool {
  if diagnostic.code.scope.as_deref() == Some("TS") {
    matches!(
      diagnostic.code.number.as_deref(),
      // A parameter cannot have a question mark and an initializer.
      Some("1015")
      // A 'declare' modifier cannot be used in an already ambient context.
        | Some("1038")
      // A 'return' statement can only be used within a function body.
        | Some("1108")
      // An implementation cannot be declared in ambient contexts.
        | Some("1183")
      // A definite assignment assertion '!' is not permitted in this context
      // (ex. `declare x!: T;` in a class).
        | Some("1255")
    )
  } else {
    match diagnostic.message.as_ref() {
      // `import.meta` in a script. It may still work at runtime (ex. in
      // Deno's CommonJS).
      "Unexpected import.meta expression" => true,
      // A TypeScript declaration as the body of a statement (ex.
      // `if (a) type A = 1;`). Only declarations without runtime code are
      // accepted, as the transformer would remove the others (ex. an enum or
      // an instantiated namespace) along with their runtime code.
      "Declaration cannot appear in a single-statement context" => {
        diagnostic.labels.first().is_some_and(|label| {
          is_type_only_single_statement_declaration(program, label.offset())
        })
      }
      _ => false,
    }
  }
}

/// Whether the declaration starting at `start` has no runtime code.
fn is_type_only_single_statement_declaration(
  program: &Program<'_>,
  start: u32,
) -> bool {
  let Some(text) = program.source_text.get(start as usize..) else {
    return false;
  };
  let keyword = text
    .split(|c: char| !c.is_ascii_alphanumeric())
    .next()
    .unwrap_or_default();
  match keyword {
    "type" | "interface" | "declare" => true,
    // ex. `while (a) module M {}`
    "module" | "namespace" => {
      let mut finder = NamespaceFinder { start, found: None };
      finder.visit_program(program);
      finder.found.unwrap_or(false)
    }
    _ => false,
  }
}

/// Finds the namespace declaration starting at a position and records
/// whether it is non-instantiated.
struct NamespaceFinder {
  start: u32,
  found: Option<bool>,
}

impl<'a> Visit<'a> for NamespaceFinder {
  fn visit_statement(&mut self, it: &Statement<'a>) {
    if self.found.is_some() {
      return;
    }
    let span = it.span();
    if span.start > self.start || span.end <= self.start {
      return;
    }
    if let Statement::TSNamespaceDeclaration(decl) = it
      && decl.span.start == self.start
    {
      self.found = Some(is_non_instantiated_namespace(decl));
      return;
    }
    walk::walk_statement(self, it);
  }
}

fn is_non_instantiated_namespace(decl: &TSNamespaceDeclaration<'_>) -> bool {
  decl.declare
    || match &decl.body {
      TSNamespaceDeclarationBody::TSNamespaceDeclaration(inner) => {
        is_non_instantiated_namespace(inner)
      }
      TSNamespaceDeclarationBody::TSModuleBlock(block) => {
        block.body.iter().all(is_type_only_statement)
      }
    }
}

fn is_type_only_statement(stmt: &Statement<'_>) -> bool {
  match stmt {
    Statement::EmptyStatement(_) => true,
    Statement::ExportDeclaration(export) => {
      is_type_only_declaration(&export.declaration)
    }
    _ => stmt.as_declaration().is_some_and(is_type_only_declaration),
  }
}

fn is_type_only_declaration(decl: &Declaration<'_>) -> bool {
  match decl {
    Declaration::TSInterfaceDeclaration(_)
    | Declaration::TSTypeAliasDeclaration(_) => true,
    Declaration::TSNamespaceDeclaration(ns) => {
      is_non_instantiated_namespace(ns)
    }
    _ => decl.declare(),
  }
}

/// Gets the default `SourceType` used by `deno_ast` for the provided media type.
pub fn get_source_type(media_type: MediaType) -> SourceType {
  match media_type {
    MediaType::TypeScript | MediaType::Mts | MediaType::Cts => SourceType::ts(),
    MediaType::Tsx => SourceType::tsx(),
    MediaType::Dts | MediaType::Dmts | MediaType::Dcts => {
      SourceType::ts().with_typescript_definition(true)
    }
    // `.jsx` files may be scripts, like `.js` files
    MediaType::Jsx => SourceType::unambiguous().with_jsx(true),
    MediaType::Mjs => SourceType::mjs(),
    MediaType::Cjs => SourceType::cjs(),
    // like swc, treat anything else (ex. an extensionless file) as JavaScript
    // that may be a script or a module
    MediaType::JavaScript
    | MediaType::Json
    | MediaType::Jsonc
    | MediaType::Json5
    | MediaType::Markdown
    | MediaType::Wasm
    | MediaType::SourceMap
    | MediaType::Css
    | MediaType::Sql
    | MediaType::Html
    | MediaType::Unknown => SourceType::unambiguous(),
  }
}

pub fn strip_bom(mut s: String) -> String {
  if s.starts_with('\u{FEFF}') {
    s.drain(..3);
  }
  s
}

fn strip_bom_from_arc(s: Arc<str>, should_panic_in_debug: bool) -> Arc<str> {
  if let Some(stripped_text) = s.strip_prefix('\u{FEFF}') {
    // this is only a perf concern, so don't crash in release
    if cfg!(debug_assertions) && should_panic_in_debug {
      panic!(
        "BOM should be stripped from text before providing it to deno_ast to avoid a file text allocation"
      );
    }
    stripped_text.into()
  } else {
    s
  }
}

#[cfg(test)]
mod test {
  use pretty_assertions::assert_eq;

  use super::*;

  #[test]
  fn should_parse_program() {
    let allocator = Allocator::default();
    let program = parse_program(
      &allocator,
      ParseParams {
        specifier: ModuleSpecifier::parse("file:///my_file.js").unwrap(),
        text: "// 1\n1 + 1\n// 2".into(),
        media_type: MediaType::JavaScript,
        capture_tokens: true,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .unwrap();
    assert_eq!(program.specifier().as_str(), "file:///my_file.js");
    assert_eq!(program.text().as_ref(), "// 1\n1 + 1\n// 2");
    assert_eq!(program.media_type(), MediaType::JavaScript);
    assert_eq!(program.body().len(), 1);
    assert_eq!(program.get_leading_comments().count(), 1);
    assert_eq!(program.comments().len(), 2);
  }

  #[test]
  fn should_error_when_lexer_stops_early() {
    // oxc's lexer stops at a character it cannot lex without flagging a
    // fatal error; the result must still be a parse error like swc produced.
    for (text, expected_line) in [
      ("# Some Markdown\n\n**bold**", 1),
      ("const a = 1;\n# not js\nconst b = 2;", 2),
      ("const a = 1;\n@", 2),
    ] {
      let allocator = Allocator::default();
      let err = parse_module(
        &allocator,
        ParseParams {
          specifier: ModuleSpecifier::parse("file:///my_file.js").unwrap(),
          text: text.into(),
          media_type: MediaType::JavaScript,
          capture_tokens: false,
          maybe_source_type: None,
          scope_analysis: false,
        },
      )
      .err()
      .unwrap_or_else(|| panic!("expected a parse error for {text:?}"));
      assert_eq!(
        err.display_position().line_number,
        expected_line,
        "{text:?}"
      );
    }

    // trailing comments and whitespace after the last statement are fine
    let allocator = Allocator::default();
    let program = parse_module(
      &allocator,
      ParseParams {
        specifier: ModuleSpecifier::parse("file:///my_file.js").unwrap(),
        text: "const a;\n// trailing\n\n".into(),
        media_type: MediaType::JavaScript,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .unwrap();
    assert_eq!(program.diagnostics().len(), 1);
  }

  #[test]
  fn should_parse_module() {
    let allocator = Allocator::default();
    let program = parse_module(
      &allocator,
      ParseParams {
        specifier: ModuleSpecifier::parse("file:///my_file.js").unwrap(),
        text: "// 1\n1 + 1\n// 2".into(),
        media_type: MediaType::JavaScript,
        capture_tokens: true,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .unwrap();
    assert!(program.is_module());
  }

  #[test]
  fn should_handle_parse_error() {
    let allocator = Allocator::default();
    let diagnostic = parse_module(
      &allocator,
      ParseParams {
        specifier: ModuleSpecifier::parse("file:///my_file.js").unwrap(),
        text: "t u".into(),
        media_type: MediaType::JavaScript,
        capture_tokens: true,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .err()
    .unwrap();
    assert_eq!(diagnostic.specifier().as_str(), "file:///my_file.js");
  }

  #[test]
  fn should_error_on_module_syntax_in_script() {
    let allocator = Allocator::default();
    let diagnostic = parse_program(
      &allocator,
      ParseParams {
        specifier: ModuleSpecifier::parse("file:///my_file.cjs").unwrap(),
        text: "export class Test {}".into(),
        media_type: MediaType::Cjs,
        capture_tokens: true,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .err()
    .unwrap();
    assert_eq!(
      diagnostic.message(),
      "'import', and 'export' cannot be used outside of module code"
    );
  }

  #[test]
  fn should_get_leading_comments_after_hashbang() {
    let allocator = Allocator::default();
    let program = parse_program(
      &allocator,
      ParseParams {
        specifier: ModuleSpecifier::parse("file:///my_file.js").unwrap(),
        text: "#!/bin/sh deno\n// 1\n".into(),
        media_type: MediaType::JavaScript,
        capture_tokens: true,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .unwrap();
    assert_eq!(program.get_leading_comments().count(), 1);
  }

  #[test]
  fn test_parse_export_equals() {
    let allocator = Allocator::default();
    assert!(
      parse_program(
        &allocator,
        ParseParams {
          specifier: ModuleSpecifier::parse("file:///my_file.ts").unwrap(),
          text: "export = 5;".into(),
          media_type: MediaType::Cts,
          capture_tokens: false,
          maybe_source_type: None,
          scope_analysis: false,
        },
      )
      .is_ok()
    );
  }

  #[test]
  fn should_error_on_syntax_diagnostic() {
    let diagnostic = get_any_diagnostic("test;\nas#;");
    assert!(!diagnostic.message().is_empty());
  }

  #[test]
  fn should_error_without_issue_when_there_exists_multi_byte_char_on_line_with_syntax_error()
   {
    let diagnostic = get_any_diagnostic(concat!(
      "test;\n",
      r#"console.log("x", `duration ${d} not in range - ${min} ≥ ${d} && ${max} ≥ ${d}`),;"#,
    ));
    assert!(!diagnostic.message().is_empty());
  }

  #[test]
  fn should_diagnostic_for_no_equals_sign_in_var_decl() {
    let diagnostic =
      get_any_diagnostic("const Methods {\nf: (x, y) => x + y,\n};");
    assert!(!diagnostic.message().is_empty());
  }

  #[test]
  fn should_diganotic_when_var_stmts_sep_by_comma() {
    let diagnostic = get_any_diagnostic("let a = 0, let b = 1;");
    assert!(!diagnostic.message().is_empty());
  }

  #[test]
  fn should_diagnostic_for_exected_expr_type_alias() {
    let diagnostic =
      get_any_diagnostic("type T =\n  | unknown\n  { } & unknown;");
    assert!(!diagnostic.message().is_empty());
  }

  #[test]
  fn should_diganotic_missing_init_in_using() {
    let diagnostic = get_any_diagnostic("using test");
    assert!(!diagnostic.message().is_empty());
  }

  #[test]
  fn should_handle_parse_error_display_position() {
    let allocator = Allocator::default();
    let diagnostic = parse_module(
      &allocator,
      ParseParams {
        specifier: ModuleSpecifier::parse("file:///my_file.js").unwrap(),
        text: "t u".into(),
        media_type: MediaType::JavaScript,
        capture_tokens: true,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .err()
    .unwrap();
    assert_eq!(
      diagnostic.display_position(),
      crate::LineAndColumnDisplay {
        line_number: 1,
        column_number: 2,
      }
    );
  }

  /// Gets a diagnostic from the source - either a fatal parse error
  /// or a non-fatal diagnostic found after parsing.
  fn get_any_diagnostic(text: &str) -> ParseDiagnostic {
    let allocator = Allocator::default();
    match parse_module(
      &allocator,
      ParseParams {
        specifier: ModuleSpecifier::parse("file:///my_file.ts").unwrap(),
        text: text.to_string().into(),
        media_type: MediaType::TypeScript,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    ) {
      Err(diagnostic) => diagnostic,
      Ok(parsed) => parsed
        .diagnostics()
        .first()
        .expect("Expected at least one diagnostic")
        .to_owned(),
    }
  }

  fn parse_ts_module(text: &str) -> Result<ParseDiagnostic, ParseDiagnostic> {
    let allocator = Allocator::default();
    parse_module(
      &allocator,
      ParseParams {
        specifier: ModuleSpecifier::parse("file:///my_file.ts").unwrap(),
        text: text.to_string().into(),
        media_type: MediaType::TypeScript,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .map(|parsed| parsed.diagnostics().first().cloned().unwrap())
  }

  #[test]
  fn should_parse_brand_checks_in_js() {
    use oxc::ast::ast::ClassElement;
    use oxc::ast::ast::Statement;
    use oxc::span::GetSpan;

    let allocator = Allocator::default();
    let program = parse_module(
      &allocator,
      ParseParams {
        specifier: ModuleSpecifier::parse("file:///my_file.js").unwrap(),
        text: "class T { method() { #test in this; } }".into(),
        media_type: MediaType::JavaScript,
        capture_tokens: true,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .unwrap();

    let Statement::ClassDeclaration(class_decl) = &program.body()[0] else {
      panic!("expected a class declaration");
    };
    let ClassElement::MethodDefinition(method) = &class_decl.body.body[0]
    else {
      panic!("expected a method");
    };
    let method_stmt = &method.value.body.as_ref().unwrap().statements[0];
    assert_eq!(
      method_stmt.span().source_text(program.text()),
      "#test in this;"
    );
  }

  #[test]
  fn test_err_trailing_blank_line() {
    let diagnostic = parse_ts_module("setTimeout(() => {}),\n").err().unwrap();
    assert_eq!(
      diagnostic.to_string(),
      // should contain some context by including the previous line
      // instead of just a blank line
      [
        "SyntaxError: Unexpected token",
        "  |",
        "1 | setTimeout(() => {}),",
        "  |                      ~",
        "    at file:///my_file.ts:1:22",
      ]
      .join("\n")
    );
  }

  #[test]
  fn test_err_many_trailing_blank_lines() {
    let diagnostic = parse_ts_module("setTimeout(() => {}),\n\n\n\n\n\n\n\n")
      .err()
      .unwrap();
    assert_eq!(
      diagnostic.to_string(),
      // should contain some context by including the expression
      [
        "SyntaxError: Unexpected token",
        "  |",
        "1 | setTimeout(() => {}),",
        "  |                      ~",
        "    at file:///my_file.ts:1:22",
      ]
      .join("\n")
    );
  }

  #[test]
  fn test_strip_bom() {
    let text = "\u{FEFF}test";
    assert_eq!(strip_bom(text.to_string()), "test");
    let text = "test";
    assert_eq!(strip_bom(text.to_string()), "test");
    let text = "";
    assert_eq!(strip_bom(text.to_string()), "");
  }

  #[test]
  fn test_strip_bom_arc() {
    let text = "\u{FEFF}test";
    assert_eq!(strip_bom_from_arc(text.into(), false), "test".into());
    let text = "test";
    assert_eq!(strip_bom_from_arc(text.into(), false), "test".into());
    let text = "";
    assert_eq!(strip_bom_from_arc(text.into(), false), "".into());
  }
}
