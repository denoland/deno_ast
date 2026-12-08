// Copyright 2018-2024 the Deno authors. All rights reserved. MIT license.

use std::borrow::Cow;
use std::path::Path;

use deno_media_type::MediaType;
use thiserror::Error;

use oxc::allocator::Allocator;
use oxc::ast::ast::Program;
use oxc::ast_visit::VisitMut;
use oxc::semantic::SemanticBuilder;
use oxc::transformer::{
  DecoratorOptions, HelperLoaderMode, HelperLoaderOptions, JsxOptions,
  TransformOptions, Transformer, TypeScriptOptions,
};

use crate::EmitError;
use crate::EmitOptions;
use crate::EmittedSourceText;
use crate::ModuleKind;
use crate::ModuleSpecifier;
use crate::ParseDiagnostic;
use crate::ParseDiagnostics;
use crate::ParseDiagnosticsError;
use crate::ParsedSource;

use deno_error::JsError;

mod comments;
mod helpers;
mod jsx_precompile;
mod transforms;

/// Holds whether the `ParsedSource` was cloned or consumed (owned) during
/// transpilation. This is useful for logging in the CLI when transpilation
/// occurs when a `ParsedSource` is cloned, as it's a performance issue.
#[derive(Debug, Clone)]
pub enum TranspileResult {
  /// The `ParsedSource` needed to be cloned in order to transpile.
  ///
  /// This is a performance issue and you should strive to get an `Owned` result.
  Cloned(EmittedSourceText),
  /// The emit occurred consuming the `ParsedSource` without cloning.
  Owned(EmittedSourceText),
}

impl TranspileResult {
  pub fn into_source(self) -> EmittedSourceText {
    match self {
      TranspileResult::Owned(source) => source,
      TranspileResult::Cloned(source) => source,
    }
  }
}

#[derive(Debug, Error, JsError)]
pub enum TranspileError {
  /// Parse errors that prevent transpiling.
  #[class(inherit)]
  #[error(transparent)]
  ParseErrors(#[from] ParseDiagnosticsError),
  #[class(inherit)]
  #[error(transparent)]
  TransformProgram(#[from] TransformProgramError),
  #[class(type)]
  #[error("{0}")]
  EmitDiagnostic(String),
  #[class(inherit)]
  #[error(transparent)]
  Emit(#[from] EmitError),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ImportsNotUsedAsValues {
  Remove,
  Preserve,
  Error,
}

#[derive(Debug, Clone, Hash)]
pub struct JsxClassicOptions {
  /// When transforming JSX, what value should be used for the JSX factory.
  /// Defaults to `React.createElement`.
  pub factory: String,
  /// When transforming JSX, what value should be used for the JSX fragment
  /// factory.  Defaults to `React.Fragment`.
  pub fragment_factory: String,
}

impl Default for JsxClassicOptions {
  fn default() -> Self {
    Self {
      factory: "React.createElement".into(),
      fragment_factory: "React.Fragment".into(),
    }
  }
}

#[derive(Debug, Clone, Hash)]
pub struct JsxAutomaticOptions {
  /// If it is in development mode, meaning that it should import `jsx-dev-runtime`
  /// and transform JSX using `jsxDEV` import from the JSX import source as well as
  /// provide additional debug information to the JSX factory.
  pub development: bool,
  /// The string module specifier to implicitly import JSX factories from when
  /// transpiling JSX.
  pub import_source: Option<String>,
}

#[derive(Debug, Clone, Hash)]
pub struct JsxPrecompileOptions {
  pub automatic: JsxAutomaticOptions,
  /// List of elements that should not be precompiled when the JSX precompile
  /// transform is used.
  pub skip_elements: Option<Vec<String>>,
  /// List of properties/attributes that should always be treated as
  /// dynamic.
  pub dynamic_props: Option<Vec<String>>,
}

#[derive(Debug, Clone, Hash)]
pub enum JsxRuntime {
  Classic(JsxClassicOptions),
  Automatic(JsxAutomaticOptions),
  /// Transforms JSX into static strings that need to be concatenated
  /// with dynamic content.
  Precompile(JsxPrecompileOptions),
}

impl Default for JsxRuntime {
  fn default() -> Self {
    Self::Classic(Default::default())
  }
}

impl JsxRuntime {
  pub fn automatic(&self) -> Option<&JsxAutomaticOptions> {
    match self {
      JsxRuntime::Classic(_) => None,
      JsxRuntime::Automatic(o) => Some(o),
      JsxRuntime::Precompile(o) => Some(&o.automatic),
    }
  }

  pub fn classic(&self) -> Option<&JsxClassicOptions> {
    match self {
      JsxRuntime::Classic(o) => Some(o),
      JsxRuntime::Automatic(_) | JsxRuntime::Precompile(_) => None,
    }
  }

  pub fn precompile(&self) -> Option<&JsxPrecompileOptions> {
    match self {
      JsxRuntime::Classic(_) | JsxRuntime::Automatic(_) => None,
      JsxRuntime::Precompile(o) => Some(o),
    }
  }
}

#[derive(Debug, Default, Clone, Hash)]
pub enum DecoratorsTranspileOption {
  /// Leave decorators as-is.
  #[default]
  None,
  /// TC39 Decorators Proposal - https://github.com/tc39/proposal-decorators
  Ecma,
  /// TypeScript experimental decorators.
  LegacyTypeScript {
    /// Also emit experimental decorator meta data.
    emit_metadata: bool,
  },
}

/// Options which can be adjusted when transpiling a module.
///
/// This implements `Hash` so the CLI can use it to bust the emit cache.
#[derive(Debug, Clone, Hash)]
pub struct TranspileOptions {
  /// Kind of decorators to use.
  pub decorators: DecoratorsTranspileOption,
  /// `true` changes type stripping behaviour so that _only_ `type` imports
  /// are stripped.
  pub verbatim_module_syntax: bool,
  /// What to do with import statements that only import types i.e. whether to
  /// remove them (`Remove`), keep them as side-effect imports (`Preserve`)
  /// or error (`Error`). Defaults to `Remove`.
  pub imports_not_used_as_values: ImportsNotUsedAsValues,
  /// Options for transforming JSX. Will not transform when `None`.
  pub jsx: Option<JsxRuntime>,
  /// Should import declarations be transformed to variable declarations using
  /// a dynamic import. This is useful for import & export declaration support
  /// in script contexts such as the Deno REPL.  Defaults to `false`.
  pub var_decl_imports: bool,
}

impl Default for TranspileOptions {
  fn default() -> Self {
    TranspileOptions {
      decorators: DecoratorsTranspileOption::default(),
      verbatim_module_syntax: false,
      imports_not_used_as_values: ImportsNotUsedAsValues::Remove,
      jsx: Some(Default::default()),
      var_decl_imports: false,
    }
  }
}

/// Transpile options specific to the module being transpiled.
///
/// This is separate from `TranspileOptions` in order for that to
/// be shared across modules, but this to be changed per module.
#[derive(Debug, Default, Clone, Hash)]
pub struct TranspileModuleOptions {
  /// The kind of module being transpiled.
  ///
  /// Defaults to being derived from the media type of the parsed source.
  pub module_kind: Option<ModuleKind>,
}

impl<'a> ParsedSource<'a> {
  /// Transform a TypeScript file into a JavaScript file.
  pub fn transpile(
    &mut self,
    allocator: &'a Allocator,
    transpile_options: &TranspileOptions,
    transpile_module_options: &TranspileModuleOptions,
    emit_options: &EmitOptions,
  ) -> Result<EmittedSourceText, TranspileError> {
    let module_kind = transpile_module_options.module_kind.unwrap_or({
      if matches!(self.media_type, MediaType::Cjs | MediaType::Cts) {
        ModuleKind::Cjs
      } else {
        ModuleKind::Esm
      }
    });
    ensure_no_fatal_diagnostics(self.diagnostics.for_module_kind(module_kind))?;

    // A CommonJS module without ES module syntax is transpiled as a script so
    // that `import x = require()` / `export =` lower to `require` /
    // `module.exports` and the JSX import source is required instead of
    // imported.
    if module_kind.is_cjs()
      && self.program.source_type.is_module()
      && crate::parsed_source::compute_is_script_from_body(&self.program.body)
    {
      transforms::CjsScriptExports::new(allocator).transform(&mut self.program);
    }

    let transpile_options =
      resolve_transpile_options(self.media_type, transpile_options);
    ensure_no_ecma_decorators(
      &self.program,
      &transpile_options,
      &self.specifier,
      self.text_info_lazy(),
    )?;

    // If @jsxImportSource pragma is found in comments, switch to automatic
    // runtime to match SWC/Babel behavior where @jsxImportSource implies
    // automatic runtime.
    let transpile_options = maybe_upgrade_jsx_for_pragma(
      &transpile_options,
      &self.program.comments,
      self.text.as_ref(),
    );
    ensure_no_classic_jsx_pragmas_with_automatic_runtime(
      &self.program,
      &transpile_options,
      &self.specifier,
      self.text_info_lazy(),
    )?;

    let comment_anchors = (!emit_options.remove_comments)
      .then(|| comments::CommentAnchors::collect(&self.program));

    // Apply custom pre-transforms
    if transpile_options.var_decl_imports {
      let mut strip_exports = transforms::StripExports::new(allocator);
      strip_exports.visit_program(&mut self.program);

      // Transform import declarations to variable declarations before
      // the TS pass so that the transformer doesn't optimize them away
      let mut import_to_var = transforms::ImportDeclsToVarDecls::new(allocator);
      import_to_var.visit_program(&mut self.program);
    }

    if self.program.source_type.is_typescript() {
      let source_text = self.program.source_text;
      transforms::HoistFieldInitializers::new(allocator, source_text)
        .visit_program(&mut self.program);
      transforms::RemoveLabeledTypes::new(allocator)
        .visit_program(&mut self.program);
    }

    // Run precompile JSX pass BEFORE the OXC transformer so it sees raw JSX
    if transpile_options
      .jsx
      .as_ref()
      .map(|jsx| jsx.precompile().is_some())
      .unwrap_or(false)
    {
      let mut jsx_precompile = jsx_precompile::JsxPrecompile::new(
        allocator,
        transpile_options
          .jsx
          .as_ref()
          .and_then(|jsx| jsx.automatic())
          .and_then(|a| a.import_source.clone()),
        transpile_options
          .jsx
          .as_ref()
          .and_then(|jsx| jsx.precompile())
          .and_then(|p| p.skip_elements.clone()),
        transpile_options
          .jsx
          .as_ref()
          .and_then(|jsx| jsx.precompile())
          .and_then(|p| p.dynamic_props.clone()),
      );
      jsx_precompile.visit_program(&mut self.program);
    }

    // Build OXC TransformOptions
    let transform_options =
      build_transform_options(&transpile_options, &self.specifier);

    // Run semantic analysis to get scoping info. This also checks for early
    // errors the parser doesn't report (ex. legacy octal literals in strict
    // mode).
    let semantic_ret = SemanticBuilder::new()
      .with_check_syntax_error(true)
      .with_enum_eval(true)
      .build(&self.program);
    let semantic_errors = semantic_ret
      .diagnostics
      .into_iter()
      .filter(is_fatal_semantic_error)
      .collect::<Vec<_>>();
    if !semantic_errors.is_empty() {
      let text_info = self.text_info_lazy().clone();
      return Err(TranspileError::ParseErrors(ParseDiagnosticsError(
        semantic_errors
          .into_iter()
          .map(|err| {
            ParseDiagnostic::from_oxc_diagnostic(
              err,
              &self.specifier,
              text_info.clone(),
            )
          })
          .collect(),
      )));
    }
    let mut scoping = semantic_ret.semantic.into_scoping();
    if transpile_options.verbatim_module_syntax {
      keep_type_export_specifiers(&self.program, &mut scoping);
    }
    set_source_type_for_module_kind(&mut self.program, module_kind);

    // Run OXC transformer (TS strip, JSX, decorators, etc.)
    let transformer = Transformer::new(
      allocator,
      Path::new(self.specifier.as_str()),
      &transform_options,
    );
    let transform_ret =
      transformer.build_with_scoping(scoping, &mut self.program);
    ensure_no_transform_errors(&transform_ret.diagnostics)?;
    helpers::inline_helpers(allocator, &mut self.program)
      .map_err(TransformProgramError::Transform)?;

    // Apply custom post-transforms: transform any import declarations
    // inserted by the JSX transform to variable declarations
    let has_jsx_transform = transpile_options.jsx.is_some();
    if transpile_options.var_decl_imports && has_jsx_transform {
      let mut import_to_var = transforms::ImportDeclsToVarDecls::new(allocator);
      import_to_var.visit_program(&mut self.program);
    }

    let (trailing_comments, inline_comments) = match comment_anchors {
      Some(comment_anchors) => {
        comment_anchors.prepare_comments(&mut self.program);
        comments::collect_comments_to_reinsert(&self.program)
      }
      None => (Vec::new(), Vec::new()),
    };

    // Emit
    let file_name = self.specifier.as_str();
    Ok(crate::emit::emit_with_trailing_comments(
      &self.program,
      self.text.as_ref(),
      file_name,
      emit_options,
      &trailing_comments,
      &inline_comments,
    )?)
  }
}

fn resolve_transpile_options(
  media_type: MediaType,
  options: &TranspileOptions,
) -> Cow<'_, TranspileOptions> {
  if options.jsx.is_some() {
    let allows_jsx = matches!(media_type, MediaType::Jsx | MediaType::Tsx);
    if !allows_jsx {
      return Cow::Owned(TranspileOptions {
        jsx: None,
        ..(options.clone())
      });
    }
  }

  Cow::Borrowed(options)
}

/// Scan program comments for `@jsxImportSource` pragma. If found and the
/// current JSX runtime is Classic, upgrade to Automatic to match the behavior
/// of SWC/Babel where `@jsxImportSource` implies automatic runtime.
fn maybe_upgrade_jsx_for_pragma<'a>(
  options: &Cow<'a, TranspileOptions>,
  comments: &[oxc::ast::ast::Comment],
  source_text: &str,
) -> Cow<'a, TranspileOptions> {
  let Some(import_source) = jsx_import_source_pragma(comments, source_text)
  else {
    return options.clone();
  };

  match &options.jsx {
    Some(JsxRuntime::Classic(_)) => Cow::Owned(TranspileOptions {
      jsx: Some(JsxRuntime::Automatic(JsxAutomaticOptions {
        development: false,
        import_source: Some(import_source),
      })),
      ..(options.as_ref().clone())
    }),
    Some(JsxRuntime::Automatic(automatic)) => Cow::Owned(TranspileOptions {
      jsx: Some(JsxRuntime::Automatic(JsxAutomaticOptions {
        import_source: Some(import_source),
        ..automatic.clone()
      })),
      ..(options.as_ref().clone())
    }),
    Some(JsxRuntime::Precompile(precompile)) => Cow::Owned(TranspileOptions {
      jsx: Some(JsxRuntime::Precompile(JsxPrecompileOptions {
        automatic: JsxAutomaticOptions {
          import_source: Some(import_source),
          ..precompile.automatic.clone()
        },
        ..precompile.clone()
      })),
      ..(options.as_ref().clone())
    }),
    None => options.clone(),
  }
}

/// Errors on `@jsx` and `@jsxFrag` pragmas when the JSX runtime is
/// automatic, where they have no effect, like swc did.
fn ensure_no_classic_jsx_pragmas_with_automatic_runtime(
  program: &Program<'_>,
  options: &TranspileOptions,
  specifier: &ModuleSpecifier,
  text_info: &crate::SourceTextInfo,
) -> Result<(), ParseDiagnosticsError> {
  use oxc::ast::CommentKind;
  use oxc::span::GetSpan;

  if !program.source_type.is_jsx() {
    return Ok(());
  }
  let mut is_automatic = match &options.jsx {
    None => return Ok(()),
    Some(JsxRuntime::Classic(_)) => false,
    Some(JsxRuntime::Automatic(_) | JsxRuntime::Precompile(_)) => true,
  };

  // Like swc, the pragmas are read from the comments before the first
  // statement, then those before each statement until one has a pragma.
  let source_text = program.source_text;
  let mut statement_starts = program.body.iter().map(|s| s.span().start);
  let mut errors = Vec::new();
  let mut group_start = 0;
  loop {
    let group_end = statement_starts.next();
    let comments = program.comments.iter().filter(|comment| {
      comment.kind != CommentKind::Line
        && comment.span.start >= group_start
        && group_end.is_none_or(|end| comment.span.end <= end)
    });
    let mut found = false;
    let mut pragmas = Vec::new();
    for comment in comments {
      let text = comment.content_span().source_text(source_text);
      for line in text.lines() {
        let line = line.trim();
        let line = line.strip_prefix('*').map_or(line, str::trim);
        if !line.starts_with("@jsx") {
          continue;
        }
        let mut words = line.split_whitespace();
        while let Some(pragma) = words.next() {
          let value = words.next();
          match (pragma, value) {
            ("@jsxRuntime", Some("classic")) => is_automatic = false,
            ("@jsxRuntime", Some("automatic")) => is_automatic = true,
            ("@jsxRuntime", Some(_)) => {
              errors.push((
                comment.span,
                "Runtime must be either `classic` or `automatic`.",
              ));
              continue;
            }
            ("@jsxImportSource", Some(_)) => is_automatic = true,
            ("@jsx", Some(value)) if is_valid_jsx_pragma(value) => {
              pragmas.push((
                comment.span,
                "pragma cannot be set when runtime is automatic",
              ));
            }
            ("@jsxFrag", Some(value)) if is_valid_jsx_pragma(value) => {
              pragmas.push((
                comment.span,
                "pragmaFrag cannot be set when runtime is automatic",
              ));
            }
            _ => continue,
          }
          found = true;
        }
      }
    }
    // the runtime is set by any pragma in the group
    if is_automatic {
      errors.extend(pragmas);
    }
    match group_end {
      Some(end) if !found => group_start = end,
      _ => break,
    }
  }

  if errors.is_empty() {
    return Ok(());
  }
  Err(ParseDiagnosticsError(
    errors
      .into_iter()
      .map(|(span, message)| {
        ParseDiagnostic::from_message(
          message.to_string(),
          specifier,
          text_info.clone(),
          span,
        )
      })
      .collect(),
  ))
}

/// Whether a pragma's value is an identifier or a member expression.
fn is_valid_jsx_pragma(value: &str) -> bool {
  use oxc::syntax::identifier::is_identifier_part;
  use oxc::syntax::identifier::is_identifier_start;

  value.starts_with(is_identifier_start)
    && value.chars().all(|c| c == '.' || is_identifier_part(c))
}

fn jsx_import_source_pragma(
  comments: &[oxc::ast::ast::Comment],
  source_text: &str,
) -> Option<String> {
  comments.iter().find_map(|comment| {
    let text = comment.content_span().source_text(source_text);
    parse_jsx_import_source_pragma(text)
  })
}

fn parse_jsx_import_source_pragma(text: &str) -> Option<String> {
  const PRAGMA: &str = "@jsxImportSource";
  let (_, after_pragma) = text.split_once(PRAGMA)?;
  after_pragma
    .split_whitespace()
    .next()
    .filter(|value| !value.is_empty())
    .map(ToOwned::to_owned)
}

fn build_transform_options(
  options: &TranspileOptions,
  _specifier: &ModuleSpecifier,
) -> TransformOptions {
  let typescript = TypeScriptOptions {
    only_remove_type_imports: options.verbatim_module_syntax,
    // inline `const enum` values like TypeScript does
    optimize_const_enums: true,
    ..Default::default()
  };

  let jsx = if let Some(jsx_runtime) = &options.jsx {
    match jsx_runtime {
      JsxRuntime::Classic(classic) => JsxOptions {
        jsx_plugin: true,
        display_name_plugin: false,
        jsx_self_plugin: false,
        jsx_source_plugin: false,
        runtime: oxc::transformer::JsxRuntime::Classic,
        development: false,
        throw_if_namespace: false,
        pure: true,
        import_source: None,
        pragma: Some(classic.factory.clone()),
        pragma_frag: Some(classic.fragment_factory.clone()),
        ..Default::default()
      },
      JsxRuntime::Automatic(automatic) => JsxOptions {
        jsx_plugin: true,
        display_name_plugin: false,
        jsx_self_plugin: automatic.development,
        jsx_source_plugin: automatic.development,
        runtime: oxc::transformer::JsxRuntime::Automatic,
        development: automatic.development,
        throw_if_namespace: false,
        pure: true,
        import_source: automatic.import_source.clone(),
        ..Default::default()
      },
      JsxRuntime::Precompile(_) => {
        // Disable jsx_plugin so OXC doesn't transform JSX before our
        // custom precompile pass gets to see the raw JSX elements.
        JsxOptions {
          jsx_plugin: false,
          ..Default::default()
        }
      }
    }
  } else {
    JsxOptions::default()
  };

  let decorator = match &options.decorators {
    DecoratorsTranspileOption::None => DecoratorOptions::default(),
    DecoratorsTranspileOption::Ecma => DecoratorOptions {
      legacy: false,
      emit_decorator_metadata: false,
      strict_null_checks: true,
    },
    DecoratorsTranspileOption::LegacyTypeScript { emit_metadata } => {
      DecoratorOptions {
        legacy: true,
        emit_decorator_metadata: *emit_metadata,
        strict_null_checks: true,
      }
    }
  };

  TransformOptions {
    typescript,
    jsx,
    decorator,
    // oxc can't inline helpers itself, so they're imported from a
    // placeholder module that `helpers::inline_helpers` replaces.
    helper_loader: HelperLoaderOptions {
      module_name: helpers::HELPER_MODULE.into(),
      mode: HelperLoaderMode::Runtime,
    },
    ..Default::default()
  }
}

/// With `verbatimModuleSyntax`, TypeScript requires `export type` to export
/// a type, so swc kept `export { T }` (and `export default T`) for a type
/// `T`, which then fails when the module is loaded. oxc's transformer removes
/// them, so the references are unresolved to make it keep them.
fn keep_type_export_specifiers(
  program: &Program<'_>,
  scoping: &mut oxc::semantic::Scoping,
) {
  use oxc::ast::ast::ExportDefaultDeclarationKind;
  use oxc::ast::ast::IdentifierReference;
  use oxc::ast::ast::ModuleExportName;
  use oxc::ast::ast::Statement;

  fn refers_to_type(
    ident: &IdentifierReference<'_>,
    scoping: &oxc::semantic::Scoping,
  ) -> bool {
    // the check oxc's transformer removes exports by
    let reference = scoping.get_reference(ident.reference_id());
    reference.symbol_id().is_some_and(|symbol_id| {
      reference.is_type()
        || scoping.symbol_flags(symbol_id).is_ambient()
          && scoping
            .symbol_redeclarations(symbol_id)
            .iter()
            .all(|r| r.flags.is_ambient())
    })
  }

  let mut references = Vec::new();
  for stmt in &program.body {
    match stmt {
      Statement::ExportNamedDeclaration(export)
        if !export.export_kind.is_type() =>
      {
        references.extend(export.specifiers.iter().filter_map(|specifier| {
          match &specifier.local {
            ModuleExportName::IdentifierReference(ident)
              if !specifier.export_kind.is_type() =>
            {
              Some(ident)
            }
            _ => None,
          }
        }));
      }
      Statement::ExportDefaultDeclaration(export) => {
        if let ExportDefaultDeclarationKind::Identifier(ident) =
          &export.declaration
        {
          references.push(&**ident);
        }
      }
      _ => {}
    }
  }
  for ident in references {
    if refers_to_type(ident, scoping) {
      let reference_id = ident.reference_id();
      scoping.delete_reference(reference_id);
      let reference = scoping.get_reference(reference_id);
      let unresolved = oxc::syntax::reference::Reference::new(
        reference.node_id(),
        reference.scope_id(),
        reference.flags(),
      );
      *scoping.get_reference_mut(reference_id) = unresolved;
    }
  }
}

/// oxc can't lower TC39 decorators, so error instead of emitting code that
/// fails to parse in runtimes without native decorator support.
fn ensure_no_ecma_decorators(
  program: &Program<'_>,
  options: &TranspileOptions,
  specifier: &ModuleSpecifier,
  text_info: &crate::SourceTextInfo,
) -> Result<(), ParseDiagnosticsError> {
  use oxc::ast_visit::Visit;

  struct FindDecorator(Option<oxc::span::Span>);
  impl<'a> Visit<'a> for FindDecorator {
    fn visit_decorator(&mut self, it: &oxc::ast::ast::Decorator<'a>) {
      self.0.get_or_insert(it.span);
    }
  }

  if !matches!(options.decorators, DecoratorsTranspileOption::Ecma) {
    return Ok(());
  }
  let mut finder = FindDecorator(None);
  finder.visit_program(program);
  match finder.0 {
    Some(span) => {
      Err(ParseDiagnosticsError(vec![ParseDiagnostic::from_message(
        concat!(
          "TC39 decorators are not supported. Use TypeScript's experimental ",
          "decorators instead by setting \"experimentalDecorators\": true in ",
          "the compiler options."
        )
        .to_string(),
        specifier,
        text_info.clone(),
        span,
      )]))
    }
    None => Ok(()),
  }
}

#[derive(Debug, Error, JsError)]
pub enum TransformProgramError {
  #[class(inherit)]
  #[error(transparent)]
  ParseDiagnostics(#[from] ParseDiagnosticsError),
  #[class(syntax)]
  #[error("{0}")]
  Transform(String),
}

/// Low level function for transforming a program using OXC's transformer.
pub fn transform_program<'a>(
  allocator: &'a Allocator,
  program: &mut Program<'a>,
  options: &TranspileOptions,
  specifier: &ModuleSpecifier,
  diagnostics: &ParseDiagnostics,
  module_kind: ModuleKind,
) -> Result<(), TransformProgramError> {
  ensure_no_fatal_diagnostics(diagnostics.for_module_kind(module_kind))?;
  let text_info = crate::SourceTextInfo::new(program.source_text.into());
  ensure_no_ecma_decorators(program, options, specifier, &text_info)?;
  ensure_no_classic_jsx_pragmas_with_automatic_runtime(
    program, options, specifier, &text_info,
  )?;

  if program.source_type.is_typescript() {
    let source_text = program.source_text;
    transforms::HoistFieldInitializers::new(allocator, source_text)
      .visit_program(program);
    transforms::RemoveLabeledTypes::new(allocator).visit_program(program);
  }

  let transform_options = build_transform_options(options, specifier);

  // Run semantic analysis
  let semantic_ret = SemanticBuilder::new().with_enum_eval(true).build(program);
  let mut scoping = semantic_ret.semantic.into_scoping();
  if options.verbatim_module_syntax {
    keep_type_export_specifiers(program, &mut scoping);
  }
  set_source_type_for_module_kind(program, module_kind);

  // Run transformer
  let transformer = Transformer::new(
    allocator,
    Path::new(specifier.as_str()),
    &transform_options,
  );
  let transform_ret = transformer.build_with_scoping(scoping, program);

  ensure_no_transform_errors(&transform_ret.diagnostics)?;
  helpers::inline_helpers(allocator, program)
    .map_err(TransformProgramError::Transform)?;

  Ok(())
}

/// The transformer inserts `import`s (ex. of the JSX runtime) into modules and
/// `require`s into scripts. A source that parsed as a script is still emitted
/// as ESM unless it's transpiled as CommonJS, so make it a module for the
/// transformer, like swc did. This must happen after the semantic checks so
/// script-only syntax isn't rejected.
fn set_source_type_for_module_kind(
  program: &mut Program<'_>,
  module_kind: ModuleKind,
) {
  if module_kind.is_esm() && program.source_type.is_script() {
    program.source_type = program.source_type.with_module(true);
  }
}

/// Whether an error from oxc's semantic checks should prevent transpiling.
fn is_fatal_semantic_error(err: &oxc::diagnostics::OxcDiagnostic) -> bool {
  err.severity == oxc::diagnostics::Severity::Error
    // swc left TypeScript's errors (ex. a parameter property in a constructor
    // overload) to the type checker
    && err.code.scope.as_deref() != Some("TS")
    // swc didn't check for redeclarations (ex. `export const a = 1;
    // export function a() {}`) and transpiled them, leaving the error to the
    // type checker or the runtime.
    && !(err.message.starts_with("Identifier `")
      && err.message.ends_with("` has already been declared"))
}

fn ensure_no_transform_errors(
  diagnostics: &oxc::diagnostics::Diagnostics,
) -> Result<(), TransformProgramError> {
  if diagnostics.has_errors() {
    let messages: Vec<String> =
      diagnostics.errors().map(|e| e.to_string()).collect();
    return Err(TransformProgramError::Transform(messages.join("\n")));
  }
  Ok(())
}

fn ensure_no_fatal_diagnostics<'a>(
  diagnostics: Box<dyn Iterator<Item = &'a ParseDiagnostic> + 'a>,
) -> Result<(), ParseDiagnosticsError> {
  let fatal_diagnostics = diagnostics
    .filter(|d| d.is_fatal())
    .cloned()
    .collect::<Vec<_>>();
  if !fatal_diagnostics.is_empty() {
    Err(ParseDiagnosticsError(fatal_diagnostics))
  } else {
    Ok(())
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  use crate::MediaType;
  use crate::ModuleSpecifier;
  use crate::ParseParams;
  use crate::SourceMapOption;
  use crate::parse_module;
  use crate::parse_program;
  use oxc::allocator::Allocator;

  use base64::Engine;
  use pretty_assertions::assert_eq;

  /// Compares a source map with the expected one, ignoring the `mappings`
  /// (which depend on the source map generator) beyond checking that there
  /// are some.
  #[track_caller]
  fn assert_source_map_eq(actual: &str, expected: &str) {
    let mut actual: serde_json::Value = serde_json::from_str(actual).unwrap();
    let mappings = actual.as_object_mut().unwrap().remove("mappings").unwrap();
    assert!(!mappings.as_str().unwrap().is_empty());
    let expected: serde_json::Value = serde_json::from_str(expected).unwrap();
    assert_eq!(actual, expected);
  }

  /// Splits emitted text into the code and the decoded inline source map.
  #[track_caller]
  fn split_inline_source_map(text: &str) -> (&str, serde_json::Value) {
    let prefix = "//# sourceMappingURL=data:application/json;base64,";
    let index = text.rfind(prefix).unwrap();
    let encoded = text[index + prefix.len()..].trim_end();
    let decoded = base64::prelude::BASE64_STANDARD.decode(encoded).unwrap();
    (&text[..index], serde_json::from_slice(&decoded).unwrap())
  }

  /// Parses `source` as a program, with the media type taken from
  /// `specifier`, and transpiles it without a source map.
  fn transpile_with_options(
    specifier: &str,
    source: &str,
    options: &TranspileOptions,
  ) -> Result<String, TranspileError> {
    transpile_with_emit_options(
      specifier,
      source,
      options,
      &EmitOptions {
        source_map: SourceMapOption::None,
        ..Default::default()
      },
    )
  }

  fn transpile_with_emit_options(
    specifier: &str,
    source: &str,
    options: &TranspileOptions,
    emit_options: &EmitOptions,
  ) -> Result<String, TranspileError> {
    let specifier = ModuleSpecifier::parse(specifier).unwrap();
    let allocator = Allocator::default();
    let mut parsed = parse_program(
      &allocator,
      ParseParams {
        media_type: MediaType::from_specifier(&specifier),
        specifier,
        text: source.into(),
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .map_err(|err| ParseDiagnosticsError(vec![err]))?;
    Ok(
      parsed
        .transpile(
          &allocator,
          options,
          &TranspileModuleOptions::default(),
          emit_options,
        )?
        .text,
    )
  }

  #[test]
  fn test_transpile() {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.ts").unwrap();
    let source = r#"
enum D {
  A,
  B,
}

const enum E {
  A,
  B,
}

console.log(E.A);

namespace N {
  export enum D {
    A = "value"
  }
  export const Value = 5;
}

export class A {
  private b: string;
  protected c: number = 1;
  e: "foo";
  constructor (public d = D.A) {
    const e = "foo" as const;
    this.e = e;
    console.log(N.Value);
  }
}
    "#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::TypeScript,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .unwrap();
    let transpiled_source = program
      .transpile(
        &allocator,
        &TranspileOptions::default(),
        &TranspileModuleOptions::default(),
        &EmitOptions::default(),
      )
      .unwrap();
    let expected_text = r#"var D = /* @__PURE__ */ function(D) {
  D[D["A"] = 0] = "A";
  D[D["B"] = 1] = "B";
  return D;
}(D || {});
console.log(0);
let N;
(function(_N) {
  let D = /* @__PURE__ */ function(D) {
    D["A"] = "value";
    return D;
  }(_N.D || {});
  _N.D = D;
  const Value = _N.Value = 5;
})(N || (N = {}));
export class A {
  d;
  b;
  c;
  e;
  constructor(d = D.A) {
    this.d = d;
    this.c = 1;
    const e = "foo";
    this.e = e;
    console.log(N.Value);
  }
}
"#;
    assert_eq!(
      &transpiled_source.text[..expected_text.len()],
      expected_text
    );
    assert!(
      transpiled_source
        .text
        .contains("\n//# sourceMappingURL=data:application/json;base64,")
    );
    assert!(transpiled_source.source_map.is_none());
  }

  #[test]
  fn test_explicit_resource_management() {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.ts").unwrap();
    let source = r#"Deno.test({
  permissions: {
    net: true
  }
}, async function listenerExplicitResourceManagement() {
  let done;
  {
    using listener = Deno.listen({
      port: listenPort
    });
    done = assertRejects(()=>listener.accept(), Deno.errors.BadResource);
  }
  await done;
});
"#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::TypeScript,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .unwrap();
    let transpiled_source = program
      .transpile(
        &allocator,
        &TranspileOptions::default(),
        &TranspileModuleOptions::default(),
        &EmitOptions::default(),
      )
      .unwrap();
    // the `using` declaration is left as-is (only reformatted by the emitter)
    let expected_text = r#"Deno.test({ permissions: { net: true } }, async function listenerExplicitResourceManagement() {
  let done;
  {
    using listener = Deno.listen({ port: listenPort });
    done = assertRejects(() => listener.accept(), Deno.errors.BadResource);
  }
  await done;
});
"#;
    assert_eq!(
      &transpiled_source.text[..expected_text.len()],
      expected_text
    );
  }

  #[test]
  fn test_transpile_tsx() {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.ts").unwrap();
    let source = r#"
    export class A {
      render() {
        return <div><span></span></div>
      }
    }
    "#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::Tsx,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: true, // ensure scope analysis doesn't conflict with a second resolver pass
      },
    )
    .unwrap();
    let transpiled_source = program
      .transpile(
        &allocator,
        &TranspileOptions::default(),
        &TranspileModuleOptions::default(),
        &EmitOptions::default(),
      )
      .unwrap();
    assert!(
      transpiled_source
        .text
        .contains("React.createElement(\"div\", null")
    );
  }

  #[test]
  fn test_transpile_tsx_with_namespace() {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.ts").unwrap();
    let source = r#"
    export class A {
      render() {
        return <my:tag><span my:attr="this"></span></my:tag>
      }
    }
    "#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::Tsx,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: true, // ensure scope analysis doesn't conflict with a second resolver pass
      },
    )
    .unwrap();
    let transpiled_source = program
      .transpile(
        &allocator,
        &TranspileOptions::default(),
        &TranspileModuleOptions::default(),
        &EmitOptions::default(),
      )
      .unwrap();
    assert!(
      transpiled_source
        .text
        .contains("React.createElement(\"my:tag\", null")
    );
    assert!(transpiled_source.text.contains("\"my:attr\": \"this\""));
  }

  #[test]
  fn test_transpile_jsx_pragma() {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.ts").unwrap();
    let source = r#"
/** @jsx h */
/** @jsxFrag Fragment */
import { h, Fragment } from "https://deno.land/x/mod.ts";

function App() {
  return (
    <div><></></div>
  );
}"#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::Jsx,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: true,
      },
    )
    .unwrap();
    let code = program
      .transpile(
        &allocator,
        &TranspileOptions::default(),
        &TranspileModuleOptions::default(),
        &EmitOptions {
          remove_comments: true,
          ..Default::default()
        },
      )
      .unwrap()
      .text;
    let expected = r#"import { h, Fragment } from "https://deno.land/x/mod.ts";
function App() {
  return h("div", null, h(Fragment, null));
}"#;
    assert_eq!(&code[..expected.len()], expected);
  }

  #[test]
  fn test_transpile_jsx_import_source_pragma() {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.tsx").unwrap();
    let source = r#"
/** @jsxImportSource jsx_lib */

function App() {
  return (
    <div><></></div>
  );
}"#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::Jsx,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: true,
      },
    )
    .unwrap();
    let code = program
      .transpile(
        &allocator,
        &TranspileOptions::default(),
        &TranspileModuleOptions::default(),
        &EmitOptions {
          remove_comments: false,
          ..Default::default()
        },
      )
      .unwrap()
      .text;
    let expected = r#"import { Fragment as _Fragment, jsx as _jsx } from "jsx_lib/jsx-runtime";
/** @jsxImportSource jsx_lib */
function App() {
  return /* @__PURE__ */ _jsx("div", { children: /* @__PURE__ */ _jsx(_Fragment, {}) });
}
"#;
    assert_eq!(&code[..expected.len()], expected);
  }

  #[test]
  fn test_transpile_jsx_import_source_no_pragma() {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.tsx").unwrap();
    let source = r#"
function App() {
  return (
    <div><></></div>
  );
}"#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::Jsx,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: true,
      },
    )
    .unwrap();
    let transpile_options = TranspileOptions {
      jsx: Some(JsxRuntime::Automatic(JsxAutomaticOptions {
        import_source: Some("jsx_lib".to_string()),
        development: false,
      })),
      ..Default::default()
    };
    let code = program
      .transpile(
        &allocator,
        &transpile_options,
        &TranspileModuleOptions::default(),
        &EmitOptions {
          remove_comments: true,
          ..Default::default()
        },
      )
      .unwrap()
      .text;
    let expected = r#"import { Fragment as _Fragment, jsx as _jsx } from "jsx_lib/jsx-runtime";
function App() {
  return _jsx("div", { children: _jsx(_Fragment, {}) });
}
"#;
    assert_eq!(&code[..expected.len()], expected);
  }

  #[test]
  fn test_transpile_jsx_import_source_no_pragma_dev() {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.tsx").unwrap();
    let source = r#"function App() {
  return (
    <div><></></div>
  );
}"#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::Jsx,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: true,
      },
    )
    .unwrap();
    let transpile_options = TranspileOptions {
      jsx: Some(JsxRuntime::Automatic(JsxAutomaticOptions {
        import_source: Some("jsx_lib".to_string()),
        development: true,
      })),
      ..Default::default()
    };
    let code = program
      .transpile(
        &allocator,
        &transpile_options,
        &TranspileModuleOptions::default(),
        &EmitOptions {
          remove_comments: true,
          ..Default::default()
        },
      )
      .unwrap()
      .text;
    let expected = r#"var _jsxFileName = "https://deno.land/x/mod.tsx";
import { Fragment as _Fragment, jsxDEV as _jsxDEV } from "jsx_lib/jsx-dev-runtime";
function App() {
  return _jsxDEV("div", { children: _jsxDEV(_Fragment, {}, void 0, false, {
    fileName: _jsxFileName,
    lineNumber: 3,
    columnNumber: 10
  }, this) }, void 0, false, {
    fileName: _jsxFileName,
    lineNumber: 3,
    columnNumber: 5
  }, this);
}
"#;
    assert_eq!(&code[..expected.len()], expected);
  }

  #[test]
  fn test_transpile_jsx_import_source_pragma_var_decl_imports() {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.tsx").unwrap();
    let source = r#"
/** @jsxImportSource jsx_lib */
import * as example from "example";

function App() {
  return (
    <div><></></div>
  );
}"#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::Jsx,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: true,
      },
    )
    .unwrap();
    let transpile_options = TranspileOptions {
      var_decl_imports: true,
      ..Default::default()
    };
    let code = program
      .transpile(
        &allocator,
        &transpile_options,
        &TranspileModuleOptions::default(),
        &EmitOptions::default(),
      )
      .unwrap()
      .text;
    let expected = r#"const { Fragment: _Fragment, jsx: _jsx } = await import("jsx_lib/jsx-runtime");
/** @jsxImportSource jsx_lib */
const example = await import("example");
function App() {
  return /* @__PURE__ */ _jsx("div", { children: /* @__PURE__ */ _jsx(_Fragment, {}) });
}
"#;
    assert_eq!(&code[..expected.len()], expected);
  }

  #[test]
  fn test_transpile_jsx_import_source_cjs() {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.tsx").unwrap();
    let source = r#"
function App() {
  return (
    <div><></></div>
  );
}"#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::Jsx,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: true,
      },
    )
    .unwrap();
    let transpile_options = TranspileOptions {
      jsx: Some(JsxRuntime::Automatic(JsxAutomaticOptions {
        import_source: Some("jsx_lib".to_string()),
        development: false,
      })),
      ..Default::default()
    };
    let transpile_module_options = TranspileModuleOptions {
      module_kind: Some(ModuleKind::Cjs), // notice this
    };
    let code = program
      .transpile(
        &allocator,
        &transpile_options,
        &transpile_module_options,
        &EmitOptions {
          remove_comments: true,
          ..Default::default()
        },
      )
      .unwrap()
      .text;
    let expected = r#"var _reactJsxRuntime = require("jsx_lib/jsx-runtime");
function App() {
  return _reactJsxRuntime.jsx("div", { children: _reactJsxRuntime.jsx(_reactJsxRuntime.Fragment, {}) });
}
"#;
    assert_eq!(&code[..expected.len()], expected);
  }

  #[test]
  fn test_transpile_jsx_import_source_cjs_with_import_export() {
    let specifier = ModuleSpecifier::parse("file:///mod.tsx").unwrap();
    let source = r#"
import test = require('./test');
export import other = require('./test');
console.log(test);
console.log(other);
export import asdf = other.add;
function App() {
  return (
    <div><></></div>
  );
}"#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::Tsx,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: true,
      },
    )
    .unwrap();
    let transpile_options = TranspileOptions {
      jsx: Some(JsxRuntime::Automatic(JsxAutomaticOptions {
        import_source: Some("jsx_lib".to_string()),
        development: false,
      })),
      ..Default::default()
    };
    let transpile_module_options = TranspileModuleOptions {
      module_kind: Some(ModuleKind::Cjs), // notice this
    };
    let code = program
      .transpile(
        &allocator,
        &transpile_options,
        &transpile_module_options,
        &EmitOptions {
          remove_comments: true,
          ..Default::default()
        },
      )
      .unwrap()
      .text;
    let expected = r#"var _reactJsxRuntime = require("jsx_lib/jsx-runtime");
const test = require("./test");
const other = require("./test");
exports.other = other;
console.log(test);
console.log(other);
var asdf = other.add;
exports.asdf = asdf;
function App() {
  return _reactJsxRuntime.jsx("div", { children: _reactJsxRuntime.jsx(_reactJsxRuntime.Fragment, {}) });
}
"#;
    assert_eq!(&code[..expected.len()], expected);
  }

  #[test]
  fn test_transpile_cjs_keeps_unused_import_equals_require() {
    // swc kept an unused `import x = require()` in CommonJS so the required
    // module's side effects run, which Deno relies on
    let source = r#"import used = require("./used.js");
// side effects
import unused = require("./unused.js");
import type types = require("./types.js");
import alias = used.member;
console.log(used);
"#;
    for (specifier, module_kind) in [
      ("file:///mod.cts", None),
      ("file:///mod.ts", Some(ModuleKind::Cjs)),
    ] {
      with_parsed_program(specifier, source, |allocator, parsed| {
        let code = transpile_parsed(
          allocator,
          &mut parsed.unwrap(),
          module_kind,
          &Default::default(),
        )
        .unwrap();
        assert_eq!(
          code,
          r#"const used = require("./used.js");
// side effects
const unused = require("./unused.js");
console.log(used);
"#,
          "{specifier}"
        );
      });
    }
  }

  #[test]
  fn test_transpile_jsx_import_source_cjs_with_ts_export_equals() {
    let specifier = ModuleSpecifier::parse("file:///mod.tsx").unwrap();
    let source = r#"
export = function App() {
  return (
    <div><></></div>
  );
}"#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::Tsx,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: true,
      },
    )
    .unwrap();
    let transpile_options = TranspileOptions {
      jsx: Some(JsxRuntime::Automatic(JsxAutomaticOptions {
        import_source: Some("jsx_lib".to_string()),
        development: false,
      })),
      ..Default::default()
    };
    let transpile_module_options = TranspileModuleOptions {
      module_kind: Some(ModuleKind::Cjs), // notice this
    };
    let code = program
      .transpile(
        &allocator,
        &transpile_options,
        &transpile_module_options,
        &EmitOptions {
          remove_comments: true,
          ..Default::default()
        },
      )
      .unwrap()
      .text;
    let expected = r#"var _reactJsxRuntime = require("jsx_lib/jsx-runtime");
module.exports = function App() {
  return _reactJsxRuntime.jsx("div", { children: _reactJsxRuntime.jsx(_reactJsxRuntime.Fragment, {}) });
};
"#;
    assert_eq!(&code[..expected.len()], expected);
  }

  #[test]
  fn test_transpile_decorators() {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.ts").unwrap();
    let source = r#"
    function enumerable(value: boolean) {
      return function (
        _target: any,
        _propertyKey: string,
        descriptor: PropertyDescriptor,
      ) {
        descriptor.enumerable = value;
      };
    }

    export class A {
      @enumerable(false)
      a() {
        Test.value;
      }
    }
    "#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::TypeScript,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .unwrap();
    let code = program
      .transpile(
        &allocator,
        &TranspileOptions {
          decorators: DecoratorsTranspileOption::LegacyTypeScript {
            emit_metadata: false,
          },
          ..Default::default()
        },
        &TranspileModuleOptions::default(),
        &EmitOptions::default(),
      )
      .unwrap()
      .text;
    // the helper is inlined rather than imported from a runtime package
    let expected = r#"function _decorate(decorators, target, key, desc) {
  var c = arguments.length, r = c < 3 ? target : desc === null ? desc = Object.getOwnPropertyDescriptor(target, key) : desc, d;
  if (typeof Reflect === "object" && typeof Reflect.decorate === "function") r = Reflect.decorate(decorators, target, key, desc);
  else for (var i = decorators.length - 1; i >= 0; i--) if (d = decorators[i]) r = (c < 3 ? d(r) : c > 3 ? d(target, key, r) : d(target, key)) || r;
  return c > 3 && r && Object.defineProperty(target, key, r), r;
}
function enumerable(value) {
  return function(_target, _propertyKey, descriptor) {
    descriptor.enumerable = value;
  };
}
export class A {
  a() {
    Test.value;
  }
}
_decorate([enumerable(false)], A.prototype, "a", null);
"#;
    assert_eq!(&code[0..expected.len()], expected);
  }

  #[test]
  fn test_transpile_decorators_metadata_and_params() {
    let code = transpile_with_options(
      "file:///mod.ts",
      r#"import { dec } from "./dec.ts";
@dec
export class A {
  constructor(@dec x: string) {}
  @dec m(@dec y: Map<string, number>): string { return ""; }
}
"#,
      &TranspileOptions {
        decorators: DecoratorsTranspileOption::LegacyTypeScript {
          emit_metadata: true,
        },
        ..Default::default()
      },
    )
    .unwrap();
    // every helper is inlined and nothing is imported from a helper module
    assert!(!code.contains("helpers/"), "{code}");
    for helper in [
      "function _decorate(",
      "function _decorateMetadata(",
      "function _decorateParam(",
    ] {
      assert_eq!(code.matches(helper).count(), 1, "{helper}\n{code}");
    }
    assert!(code.contains("_decorateParam(0, dec)"), "{code}");
    assert!(
      code.contains(r#"_decorateMetadata("design:returntype", String)"#),
      "{code}"
    );
    // the user's import is kept
    assert!(
      code.contains(r#"import { dec } from "./dec.ts";"#),
      "{code}"
    );
  }

  #[test]
  fn test_transpile_decorators_cjs_inlines_helpers() {
    let code = transpile_with_options(
      "file:///mod.cts",
      "function dec(..._: any[]) {}\nclass A { @dec m() {} }\nexport = A;\n",
      &TranspileOptions {
        decorators: DecoratorsTranspileOption::LegacyTypeScript {
          emit_metadata: false,
        },
        ..Default::default()
      },
    )
    .unwrap();
    assert!(!code.contains("require("), "{code}");
    assert!(code.contains("function _decorate("), "{code}");
  }

  #[test]
  fn test_transpile_decorators_proposal_errors() {
    // oxc can't lower TC39 decorators, and emitting them unchanged fails to
    // parse in V8, so this is reported as an error at the decorator.
    let err = transpile_with_options(
      "file:///mod.ts",
      r#"function logged(f: any, c: any) { return f; }
class A { @logged m() { return 1; } }
"#,
      &TranspileOptions {
        decorators: DecoratorsTranspileOption::Ecma,
        ..Default::default()
      },
    )
    .unwrap_err();
    assert_eq!(
      err.to_string(),
      [
        "SyntaxError: TC39 decorators are not supported. Use TypeScript's experimental decorators instead by setting \"experimentalDecorators\": true in the compiler options.",
        "  |",
        "2 | class A { @logged m() { return 1; } }",
        "  |           ~~~~~~~",
        "    at file:///mod.ts:2:11",
      ]
      .join("\n")
    );

    // code without decorators is unaffected
    transpile_with_options(
      "file:///mod.ts",
      "class A { m() {} }",
      &TranspileOptions {
        decorators: DecoratorsTranspileOption::Ecma,
        ..Default::default()
      },
    )
    .unwrap();
  }

  /// Parses `source` as a program, with the media type taken from
  /// `specifier`, and calls `f` with the result.
  fn with_parsed_program<R>(
    specifier: &str,
    source: &str,
    f: impl for<'a> FnOnce(
      &'a Allocator,
      Result<ParsedSource<'a>, ParseDiagnostic>,
    ) -> R,
  ) -> R {
    let specifier = ModuleSpecifier::parse(specifier).unwrap();
    let allocator = Allocator::default();
    let parsed = parse_program(
      &allocator,
      ParseParams {
        media_type: MediaType::from_specifier(&specifier),
        specifier,
        text: source.into(),
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    );
    f(&allocator, parsed)
  }

  fn transpile_parsed<'a>(
    allocator: &'a Allocator,
    parsed: &mut ParsedSource<'a>,
    module_kind: Option<ModuleKind>,
    options: &TranspileOptions,
  ) -> Result<String, TranspileError> {
    Ok(
      parsed
        .transpile(
          allocator,
          options,
          &TranspileModuleOptions { module_kind },
          &EmitOptions {
            source_map: SourceMapOption::None,
            ..Default::default()
          },
        )?
        .text,
    )
  }

  #[test]
  fn test_transpile_top_level_for_await_without_module_syntax() {
    // swc accepted a top-level `for await` in a source without
    // `import`/`export`; oxc only allows it in a module
    for specifier in ["file:///mod.ts", "file:///mod.js", "file:///mod.tsx"] {
      let code = transpile_with_options(
        specifier,
        "for await (const x of [1]) {\n  console.log(x);\n}\n",
        &Default::default(),
      )
      .unwrap();
      assert_eq!(
        code, "for await (const x of [1]) {\n  console.log(x);\n}\n",
        "{specifier}"
      );
    }
  }

  #[test]
  fn test_parse_jsx_and_extensionless_as_scripts() {
    // `.jsx` and extensionless files may be scripts, like `.js` files, so
    // script-only syntax is allowed
    for specifier in ["file:///mod.jsx", "file:///bin/cli", "file:///mod.js"] {
      with_parsed_program(
        specifier,
        "#!/usr/bin/env node\nwith ({ a: 1 }) {\n  console.log(a);\n}\n",
        |allocator, parsed| {
          let mut parsed = parsed.unwrap();
          assert!(parsed.is_script(), "{specifier}");
          assert!(parsed.diagnostics().is_empty(), "{specifier}");
          transpile_parsed(allocator, &mut parsed, None, &Default::default())
            .unwrap();
        },
      );
    }
    // but they're still modules when they have module syntax
    with_parsed_program(
      "file:///mod.jsx",
      "export const a = <div />;",
      |_, parsed| assert!(parsed.unwrap().is_module()),
    );
  }

  #[test]
  fn test_transpile_classic_jsx_pragmas_with_automatic_runtime() {
    let automatic = TranspileOptions {
      jsx: Some(JsxRuntime::Automatic(JsxAutomaticOptions {
        development: false,
        import_source: Some("react".to_string()),
      })),
      ..Default::default()
    };
    let errors =
      |source: &str, options: &TranspileOptions| match transpile_with_options(
        "file:///mod.tsx",
        source,
        options,
      ) {
        Ok(_) => Vec::new(),
        Err(TranspileError::ParseErrors(err)) => {
          err.0.iter().map(|d| d.message().to_string()).collect()
        }
        Err(err) => panic!("{source}: {err}"),
      };

    assert_eq!(
      errors("/** @jsxFrag null */\nconst a = <></>;\n", &automatic),
      ["pragmaFrag cannot be set when runtime is automatic"]
    );
    assert_eq!(
      errors(
        "/** @jsx h\n * @jsxFrag f */\nconst a = <div />;\n",
        &automatic
      ),
      [
        "pragma cannot be set when runtime is automatic",
        "pragmaFrag cannot be set when runtime is automatic",
      ]
    );
    assert_eq!(
      errors("/** @jsxRuntime foo */\nconst a = <div />;\n", &automatic),
      ["Runtime must be either `classic` or `automatic`."]
    );
    // the classic runtime
    assert!(
      errors(
        "/** @jsx h @jsxRuntime classic */\nconst a = <div />;\n",
        &automatic
      )
      .is_empty()
    );
    assert!(
      errors(
        "/** @jsxFrag null */\nconst a = <div />;\n",
        &TranspileOptions {
          jsx: Some(JsxRuntime::Classic(Default::default())),
          ..Default::default()
        }
      )
      .is_empty()
    );
    // `@jsxImportSource` makes the runtime automatic
    assert_eq!(
      errors(
        "/** @jsxImportSource preact */\n/** @jsx h */\nconst a = <div />;\n",
        &TranspileOptions {
          jsx: Some(JsxRuntime::Classic(Default::default())),
          ..Default::default()
        }
      ),
      ["pragma cannot be set when runtime is automatic"]
    );
  }

  #[test]
  fn test_transpile_jsx_script_runtime_import_follows_module_kind() {
    let options = TranspileOptions {
      jsx: Some(JsxRuntime::Automatic(JsxAutomaticOptions {
        development: false,
        import_source: Some("react".to_string()),
      })),
      ..Default::default()
    };
    let source = "const el = <div />;\nconsole.log(el);\n";
    with_parsed_program("file:///mod.jsx", source, |allocator, parsed| {
      let mut parsed = parsed.unwrap();
      assert!(parsed.is_script());
      let code =
        transpile_parsed(allocator, &mut parsed, None, &options).unwrap();
      assert!(
        code
          .starts_with("import { jsx as _jsx } from \"react/jsx-runtime\";\n"),
        "{code}"
      );
    });
    // a `.jsx` file in a CommonJS package
    with_parsed_program("file:///mod.jsx", source, |allocator, parsed| {
      let code = transpile_parsed(
        allocator,
        &mut parsed.unwrap(),
        Some(ModuleKind::Cjs),
        &options,
      )
      .unwrap();
      assert!(
        code.starts_with(
          "var _reactJsxRuntime = require(\"react/jsx-runtime\");\n"
        ),
        "{code}"
      );
    });
  }

  #[test]
  fn test_transpile_top_level_return() {
    // JavaScript allows a top-level return (ex. in CommonJS), like swc
    for specifier in ["file:///mod.js", "file:///mod.cjs", "file:///mod.jsx"] {
      with_parsed_program(
        specifier,
        "if (true) return;\nmodule.exports = 1;\n",
        |allocator, parsed| {
          let mut parsed = parsed.unwrap();
          assert!(parsed.diagnostics().is_empty(), "{specifier}");
          transpile_parsed(allocator, &mut parsed, None, &Default::default())
            .unwrap();
        },
      );
    }
    // TypeScript reports it without failing to transpile, like swc
    with_parsed_program(
      "file:///mod.ts",
      "return 1;\n",
      |allocator, parsed| {
        let mut parsed = parsed.unwrap();
        let diagnostics = parsed.diagnostics();
        assert_eq!(diagnostics.len(), 1);
        assert!(!diagnostics[0].is_fatal());
        assert_eq!(
          diagnostics[0].message(),
          "A 'return' statement can only be used within a function body."
        );
        let code =
          transpile_parsed(allocator, &mut parsed, None, &Default::default())
            .unwrap();
        assert_eq!(code, "return 1;\n");
      },
    );
  }

  #[test]
  fn test_parse_recovers_from_unterminated_strings() {
    // swc recovered from unterminated strings, so tools like `deno lint` can
    // report them alongside other diagnostics, but transpiling fails
    let source = concat!(
      "const a = \"abc;\n",
      "const b = 'é\n",
      "const c = \"x\\\\\n",
      "let d: number = 1 ?? 2 || 3;\n",
      "export { a, b, c, d };\n",
    );
    with_parsed_program("file:///mod.ts", source, |allocator, parsed| {
      let mut parsed = parsed.unwrap();
      // every statement was parsed
      assert_eq!(parsed.body().len(), 5);
      let diagnostics = parsed
        .diagnostics()
        .iter()
        .map(|d| (d.message().to_string(), d.display_position().line_number))
        .collect::<Vec<_>>();
      assert_eq!(
        diagnostics,
        vec![
          ("Unterminated string".to_string(), 1),
          ("Unterminated string".to_string(), 2),
          ("Unterminated string".to_string(), 3),
          (
            "Logical expressions and coalesce expressions cannot be mixed"
              .to_string(),
            4
          ),
        ]
      );
      // the error points at the string, like swc
      assert_eq!(
        parsed.diagnostics()[0].to_string(),
        [
          "SyntaxError: Unterminated string",
          "  |",
          "1 | const a = \"abc;",
          "  |           ~~~~~",
          "    at file:///mod.ts:1:11",
        ]
        .join("\n")
      );
      let err =
        transpile_parsed(allocator, &mut parsed, None, &Default::default())
          .unwrap_err();
      assert!(
        err
          .to_string()
          .starts_with("SyntaxError: Unterminated string"),
        "{err}"
      );
    });

    // an error after the recovered string is still a parse error
    with_parsed_program(
      "file:///mod.ts",
      "const a = \"abc;\nlet b = 1 + ;\n",
      |_, parsed| {
        let err = parsed.err().unwrap();
        assert_eq!(err.message(), "Unterminated string");
      },
    );
  }

  #[test]
  fn test_parse_recovers_from_unterminated_string_at_eof() {
    // swc recovered from a string left unterminated by the end of the text
    // (ex. an import specifier being typed in the LSP), keeping the import
    let source = "import x from \"npm:@scope/pkg@1/c";
    with_parsed_program("file:///mod.ts", source, |allocator, parsed| {
      let mut parsed = parsed.unwrap();
      assert_eq!(parsed.body().len(), 1);
      assert_eq!(
        parsed.diagnostics()[0].to_string(),
        [
          "SyntaxError: Unterminated string",
          "  |",
          "1 | import x from \"npm:@scope/pkg@1/c",
          "  |               ~~~~~~~~~~~~~~~~~~~",
          "    at file:///mod.ts:1:15",
        ]
        .join("\n")
      );
      let err =
        transpile_parsed(allocator, &mut parsed, None, &Default::default())
          .unwrap_err();
      assert!(
        err
          .to_string()
          .starts_with("SyntaxError: Unterminated string"),
        "{err}"
      );
    });
  }

  #[test]
  fn test_parse_dts_with_statements_has_no_diagnostics() {
    // swc didn't report these, and JSR rejects any parse diagnostic
    with_parsed_program(
      "file:///mod.d.ts",
      concat!(
        "export const x: number = 1;\n",
        "console.log(x);\n",
        "using u = null;\n",
        "declare const y: number = 2;\n",
      ),
      |_, parsed| {
        let parsed = parsed.unwrap();
        assert_eq!(parsed.diagnostics(), &Vec::new());
      },
    );
    // swc reported implementations in ambient contexts, without failing to
    // transpile
    with_parsed_program(
      "file:///mod.ts",
      "declare namespace N { function f() { return 1; } }\nexport {};\n",
      |allocator, parsed| {
        let mut parsed = parsed.unwrap();
        assert_eq!(parsed.diagnostics().len(), 1);
        assert!(!parsed.diagnostics()[0].is_fatal());
        transpile_parsed(allocator, &mut parsed, None, &Default::default())
          .unwrap();
      },
    );
  }

  #[test]
  fn test_transpile_redeclaration() {
    // swc left redeclarations to the type checker or runtime
    let code = transpile_with_options(
      "file:///mod.ts",
      "export const bar = 1;\nexport function bar() {}\n",
      &Default::default(),
    )
    .unwrap();
    assert_eq!(code, "export const bar = 1;\nexport function bar() {}\n");
  }

  #[test]
  fn test_transpile_typescript_semantic_errors() {
    // swc left these to the type checker
    for source in [
      // A parameter property is only allowed in a constructor implementation.
      "class A { constructor(public p: number); constructor(public p: number) {} }",
      // Constructor implementation is missing.
      "class A { constructor(x: number); m() {} }",
      // Ambient modules cannot be nested in other modules or namespaces.
      "namespace N { declare module \"x\" {} }",
    ] {
      transpile_with_options("file:///mod.ts", source, &Default::default())
        .unwrap_or_else(|err| panic!("{source}: {err}"));
    }
  }

  #[test]
  fn test_transpile_parameter_with_question_mark_and_initializer() {
    // swc reported this but transpiled it
    let code = transpile_with_options(
      "file:///mod.ts",
      "function f(a?: number = 1) {}\n",
      &Default::default(),
    )
    .unwrap();
    assert_eq!(code, "function f(a = 1) {}\n");
  }

  #[test]
  fn test_transpile_types_as_statement_bodies() {
    let code = transpile_with_options(
      "file:///mod.ts",
      concat!(
        "if (a) type A = 1;\n",
        "while (b) interface B {}\n",
        "if (c) declare const c: number;\n",
        "label: interface X {}\n",
      ),
      &Default::default(),
    )
    .unwrap();
    assert_eq!(code, "if (a) {}\nwhile (b) {}\nif (c) {}\nlabel:;\n");

    // the transformer would drop these along with their runtime code
    for source in ["if (a) enum E { A }", "if (a) abstract class Y {}"] {
      let err =
        transpile_with_options("file:///mod.ts", source, &Default::default())
          .unwrap_err();
      assert!(
        err
          .to_string()
          .contains("Declaration cannot appear in a single-statement context"),
        "{source}: {err}"
      );
    }
  }

  #[test]
  fn test_transpile_namespaces_as_statement_bodies() {
    // a namespace without runtime code
    let code = transpile_with_options(
      "file:///mod.ts",
      concat!(
        "while (a) module M {}\n",
        "if (b) namespace N { export interface I {} type T = 1; }\n",
      ),
      &Default::default(),
    )
    .unwrap();
    assert_eq!(code, "while (a) {}\nif (b) {}\n");

    // the transformer would drop the namespace's code
    let err = transpile_with_options(
      "file:///mod.ts",
      "while (a) namespace M { export const x = 1; }",
      &Default::default(),
    )
    .unwrap_err();
    assert!(
      err
        .to_string()
        .contains("Declaration cannot appear in a single-statement context"),
      "{err}"
    );
  }

  #[test]
  fn test_transpile_ambient_errors_left_to_type_checker() {
    // tsc reports these, but swc transpiled them
    let code = transpile_with_options(
      "file:///mod.ts",
      "class A { declare x!: number; y = 1; }\n",
      &Default::default(),
    )
    .unwrap();
    assert_eq!(code, "class A {\n  y = 1;\n}\n");

    let code = transpile_with_options(
      "file:///mod.d.ts",
      "declare module \"x\" {\n  declare const foo: number;\n  export { foo };\n}\n",
      &Default::default(),
    )
    .unwrap();
    assert_eq!(code, "");
  }

  #[test]
  fn test_transpile_decorator_helpers_below_header() {
    let options = TranspileOptions {
      decorators: DecoratorsTranspileOption::LegacyTypeScript {
        emit_metadata: false,
      },
      ..Default::default()
    };
    let code = transpile_with_options(
      "file:///mod.ts",
      concat!(
        "// Copyright 2024 the authors. MIT license.\n",
        "\n",
        "/** The decorator. */\n",
        "function dec(..._: any[]) {}\n",
        "class A { @dec m() {} }\n",
      ),
      &options,
    )
    .unwrap();
    assert!(
      code.starts_with(concat!(
        "// Copyright 2024 the authors. MIT license.\n",
        "function _decorate("
      )),
      "{code}"
    );
    // the comment documenting the first statement stays with it
    assert!(
      code.contains("/** The decorator. */\nfunction dec("),
      "{code}"
    );

    // after directives, and when the first statement is removed
    let code = transpile_with_options(
      "file:///mod.ts",
      concat!(
        "\"use strict\";\n",
        "/*! license */\n",
        "import type { T } from \"./t.ts\";\n",
        "function dec(..._: any[]) {}\n",
        "class A { @dec m() {} }\n",
      ),
      &options,
    )
    .unwrap();
    assert!(
      code.starts_with(concat!(
        "\"use strict\";\n",
        "/*! license */\n",
        "function _decorate("
      )),
      "{code}"
    );
  }

  #[test]
  fn test_transpile_verbatim_module_syntax_keeps_type_exports() {
    // TypeScript requires `export type` for these. swc kept them, which fails
    // when the module is loaded, instead of silently removing them.
    let options = TranspileOptions {
      verbatim_module_syntax: true,
      ..Default::default()
    };
    let code = transpile_with_options(
      "file:///mod.ts",
      concat!(
        "import type { T } from \"./a.ts\";\n",
        "interface I {}\n",
        "type U = 1;\n",
        "export { T, I as J, type U };\n",
        "export default I;\n",
      ),
      &options,
    )
    .unwrap();
    assert_eq!(code, "export { T, I as J };\nexport default I;\n");

    // they're still removed without it
    let code = transpile_with_options(
      "file:///mod.ts",
      "import type { T } from \"./a.ts\";\nexport { T };\nexport const a = 1;\n",
      &Default::default(),
    )
    .unwrap();
    assert_eq!(code, "export const a = 1;\n");
  }

  #[test]
  fn test_parse_binary_file_points_at_replacement_character() {
    // invalid UTF-8 is decoded as U+FFFD, which is only an error outside of
    // literals and comments
    let source = concat!(
      "/* \u{FFFD} */ let t = `\u{FFFD}${a}`;\n",
      "let s = \"\u{FFFD}\";\n",
      "let x = <div title=\"\u{FFFD}\">\u{FFFD}</div>;\n",
      "let z = \u{FFFD};\n",
    );
    with_parsed_program("file:///mod.tsx", source, |_, parsed| {
      let err = parsed.unwrap_err();
      assert_eq!(err.message(), "File appears to be binary.");
      let position = err.display_position();
      assert_eq!((position.line_number, position.column_number), (4, 9));
    });
  }

  #[test]
  fn test_transpile_cjs_with_import_meta() {
    with_parsed_program(
      "file:///mod.cjs",
      "console.log(import.meta.url);\nmodule.exports = 1;\n",
      |allocator, parsed| {
        let mut parsed = parsed.unwrap();
        assert!(parsed.is_script());
        assert_eq!(parsed.diagnostics().len(), 1);
        assert!(!parsed.diagnostics()[0].is_fatal());
        let code =
          transpile_parsed(allocator, &mut parsed, None, &Default::default())
            .unwrap();
        assert_eq!(
          code,
          "console.log(import.meta.url);\nmodule.exports = 1;\n"
        );
      },
    );
    // `import`/`export` in a script is still an error
    with_parsed_program("file:///mod.cjs", "export {};", |_, parsed| {
      assert_eq!(
        parsed.err().unwrap().message(),
        "'import', and 'export' cannot be used outside of module code"
      );
    });
  }

  #[test]
  fn test_transpile_field_initializers_after_parameter_properties() {
    // initializers run after the parameter properties are assigned, like
    // swc and tsc, so they can read them
    let code = transpile_with_options(
      "file:///mod.ts",
      r#"class Base { constructor(_x: number) {} }
class C extends Base {
  static s = 1;
  doubled = this.p * 2;
  #priv = this.p;
  b;
  "str" = 1;
  [k()] = 2;
  declare d: number;
  constructor(public p: number, private q = 2) {
    super(p);
    console.log("ctor");
  }
}
const f = () => class { [k()] = 3; constructor(readonly r: number) {} };
class NoParameterProperties { a = 1; constructor(p: number) {} }
"#,
      &Default::default(),
    )
    .unwrap();
    assert_eq!(
      code,
      r#"class Base {
  constructor(_x) {}
}
class C extends Base {
  p;
  q;
  static s = 1;
  doubled;
  #priv;
  b;
  "str";
  [_key = k()];
  constructor(p, q = 2) {
    super(p);
    this.p = p;
    this.q = q;
    this.doubled = this.p * 2;
    this.#priv = this.p;
    this["str"] = 1;
    this[_key] = 2;
    console.log("ctor");
  }
}
const f = () => class {
  r;
  [_key1 = k()];
  constructor(r) {
    this.r = r;
    this[_key1] = 3;
  }
};
class NoParameterProperties {
  a = 1;
  constructor(p) {}
}
var _key, _key1;
"#
    );
  }

  #[test]
  fn test_transpile_keeps_header_above_removed_statement() {
    // the header was attached to the removed `import type`
    let code = transpile_with_options(
      "file:///mod.ts",
      r#"// Copyright 2024 Foo. MIT license.

import type { A } from "./a.ts";
import { b } from "./b.ts";
export const c: A = b;
"#,
      &Default::default(),
    )
    .unwrap();
    assert_eq!(
      code,
      r#"// Copyright 2024 Foo. MIT license.
import { b } from "./b.ts";
export const c = b;
"#
    );
  }

  #[test]
  fn test_transpile_comments_like_swc() {
    let code = transpile_with_options(
      "file:///mod.ts",
      r#"// header

/** doc for type */
type T = string;

/** doc for interface, dropped like swc */
interface I {
  /** member doc */
  x: number;
}

/** doc for fn */
export function f(a: T): void {
  const x = 1; // trailing line
  if (x) {
    return; // after return
    // dangling in block
  }
  // dangling in function
}

const obj = {
  a: 1, // trailing a
  b: `x`, // after template
};

/**
 * Indented
 *   deeper
 */
export class C {
  /**
   * Method
   */
  m() {}
}
"#,
      &Default::default(),
    )
    .unwrap();
    assert_eq!(
      code,
      r#"// header
/** doc for type */
/** doc for fn */
export function f(a) {
  const x = 1; // trailing line
  if (x) {
    return; // after return
    // dangling in block
  }
  // dangling in function
}
const obj = {
  a: 1, // trailing a
  b: `x`
};
/**
 * Indented
 *   deeper
 */
export class C {
  /**
   * Method
   */
  m() {}
}
"#
    );
  }

  #[test]
  fn test_transpile_trailing_comments_keep_source_map() {
    let source = r#"import type { T } from "./t.ts";
const a: T = 1; // one
function f() {
  return a; // two
}
"#;
    let options = TranspileOptions::default();
    let with_map = transpile_with_emit_options(
      "file:///mod.ts",
      source,
      &options,
      &EmitOptions::default(),
    )
    .unwrap();
    let (code, map) = split_inline_source_map(&with_map);
    assert_eq!(
      code,
      "const a = 1; // one\nfunction f() {\n  return a; // two\n}\nexport {};\n"
    );
    // the comments are only appended to lines, so every mapping still points
    // at the same text
    let map_json = map.to_string();
    let map = oxc_sourcemap::SourceMap::from_json_string(&map_json).unwrap();
    let code_lines = code.lines().collect::<Vec<_>>();
    let source_lines = source.lines().collect::<Vec<_>>();
    let mut checked = 0;
    for token in map.get_tokens() {
      let generated = &code_lines[token.get_dst_line() as usize]
        [token.get_dst_col() as usize..];
      let original = &source_lines[token.get_src_line() as usize]
        [token.get_src_col() as usize..];
      let len = generated
        .bytes()
        .zip(original.bytes())
        .take_while(|(a, b)| a == b)
        .count();
      if ["a", "1", "f", "return"]
        .iter()
        .any(|t| generated.starts_with(t))
      {
        assert!(len > 0, "{generated:?} <- {original:?}");
        checked += 1;
      }
    }
    assert!(checked >= 4);

    // the code is the same without a source map
    assert_eq!(
      transpile_with_options("file:///mod.ts", source, &options).unwrap(),
      code
    );
    // and comments can still be removed
    assert_eq!(
      transpile_with_emit_options(
        "file:///mod.ts",
        source,
        &options,
        &EmitOptions {
          source_map: SourceMapOption::None,
          remove_comments: true,
          ..Default::default()
        },
      )
      .unwrap(),
      "const a = 1;\nfunction f() {\n  return a;\n}\nexport {};\n"
    );
  }

  #[test]
  fn test_transpile_inline_comments() {
    let source = r#"function send(
  // deno-lint-ignore no-explicit-any
  { request }: Context<any>,
  path /*: string */,
) {}
const arr = [
  1,
  // two
  2,
  /* three */ 3,
];
cmd
  // the option
  .option("-a")
  /* another */
  ?.option("-b");
const v =
  // the value
  (x as number) * 2;
function f(a: number) {
  return (
    // not after `return`, where a line break would end the statement
    a
  );
}
"#;
    let code =
      transpile_with_options("file:///mod.ts", source, &Default::default())
        .unwrap();
    assert_eq!(
      code,
      r#"function send(
  // deno-lint-ignore no-explicit-any
  { request }, path /*: string */) {}
const arr = [
  1,
  // two
  2,
  /* three */ 3
];
cmd
  // the option
  .option("-a") /* another */ ?.option("-b");
const v = 
  // the value
  x * 2;
function f(a) {
  return a;
}
"#
    );

    // the source map points at the same code
    let with_map = transpile_with_emit_options(
      "file:///mod.ts",
      source,
      &Default::default(),
      &EmitOptions::default(),
    )
    .unwrap();
    let (map_code, map) = split_inline_source_map(&with_map);
    assert_eq!(map_code, code);
    let map_json = map.to_string();
    let map = oxc_sourcemap::SourceMap::from_json_string(&map_json).unwrap();
    let code_lines = code.lines().collect::<Vec<_>>();
    let source_lines = source.lines().collect::<Vec<_>>();
    let mut checked = 0;
    for token in map.get_tokens() {
      let generated = &code_lines[token.get_dst_line() as usize]
        [token.get_dst_col() as usize..];
      let original = &source_lines[token.get_src_line() as usize]
        [token.get_src_col() as usize..];
      for name in ["request", "path", "option", "cmd", "x", "a", "2", "3"] {
        if original.starts_with(name) {
          assert!(generated.starts_with(name), "{generated:?} <- {original:?}");
          checked += 1;
        }
      }
    }
    assert!(checked >= 10, "{checked}");

    // and comments can still be removed
    assert!(
      !transpile_with_emit_options(
        "file:///mod.ts",
        source,
        &Default::default(),
        &EmitOptions {
          source_map: SourceMapOption::None,
          remove_comments: true,
          ..Default::default()
        },
      )
      .unwrap()
      .contains("/*")
    );
  }

  #[test]
  fn test_transpile_inline_comments_moved_code() {
    // a class field initializer moved to the constructor keeps its mapping,
    // which mustn't place the next field's comment there
    let code = transpile_with_options(
      "file:///mod.ts",
      r#"class A {
  constructor(private p: number) {}
  /** done? */
  private d: boolean = false
  /** check */
  private c = 1
}
"#,
      &Default::default(),
    )
    .unwrap();
    assert_eq!(code.matches("/** check */").count(), 1, "{code}");
    assert!(!code.contains("false /**"), "{code}");
  }

  #[test]
  fn test_transpile_inline_sources() {
    let specifier = ModuleSpecifier::parse("file:///mod.ts").unwrap();
    let source = "const a: number = 1;\n";
    let transpile = |emit_options: EmitOptions| {
      let allocator = Allocator::default();
      let mut parsed = parse_module(
        &allocator,
        ParseParams {
          specifier: specifier.clone(),
          text: source.into(),
          media_type: MediaType::TypeScript,
          capture_tokens: false,
          maybe_source_type: None,
          scope_analysis: false,
        },
      )
      .unwrap();
      parsed
        .transpile(
          &allocator,
          &TranspileOptions::default(),
          &TranspileModuleOptions::default(),
          &emit_options,
        )
        .unwrap()
    };

    for inline_sources in [true, false] {
      // a separate source map
      let emitted = transpile(EmitOptions {
        source_map: SourceMapOption::Separate,
        inline_sources,
        ..Default::default()
      });
      let map: serde_json::Value =
        serde_json::from_str(emitted.source_map.as_deref().unwrap()).unwrap();
      assert_eq!(
        map.get("sourcesContent"),
        inline_sources.then(|| serde_json::json!([source])).as_ref(),
        "inline_sources: {inline_sources}"
      );

      // an inline source map
      let emitted = transpile(EmitOptions {
        source_map: SourceMapOption::Inline,
        inline_sources,
        ..Default::default()
      });
      let (_, map) = split_inline_source_map(&emitted.text);
      assert_eq!(
        map.get("sourcesContent").is_some(),
        inline_sources,
        "inline_sources: {inline_sources}"
      );
    }
  }

  #[test]
  fn test_transpile_no_decorators() {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.ts").unwrap();
    let source = r#"
    function enumerable(value: boolean) {
      return function (
        _target: any,
        _propertyKey: string,
        descriptor: PropertyDescriptor,
      ) {
        descriptor.enumerable = value;
        return descriptor;
      };
    }

    export class A {
      @enumerable(false)
      a() {
        Test.value;
      }
    }
    "#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::TypeScript,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .unwrap();
    let code = program
      .transpile(
        &allocator,
        &TranspileOptions::default(),
        &TranspileModuleOptions::default(),
        &EmitOptions::default(),
      )
      .unwrap()
      .text;
    let expected = r#"function enumerable(value) {
  return function(_target, _propertyKey, descriptor) {
    descriptor.enumerable = value;
    return descriptor;
  };
}
export class A {
  @enumerable(false) a() {
    Test.value;
  }
}
"#;
    assert_eq!(&code[0..expected.len()], expected);
  }

  #[test]
  fn transpile_handle_code_nested_in_ts_nodes_with_jsx_pass() {
    // from issue 12409
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.ts").unwrap();
    let source = r#"
export function g() {
  let algorithm: any
  algorithm = {}

  return <Promise>(
    test(algorithm, false, keyUsages)
  )
}
  "#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::TypeScript,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .unwrap();
    let transpile_options = TranspileOptions {
      jsx: Some(Default::default()),
      ..Default::default()
    };
    let code = program
      .transpile(
        &allocator,
        &transpile_options,
        &TranspileModuleOptions::default(),
        &EmitOptions::default(),
      )
      .unwrap()
      .text;
    let expected = r#"export function g() {
  let algorithm;
  algorithm = {};
  return test(algorithm, false, keyUsages);
}"#;
    assert_eq!(&code[..expected.len()], expected);
  }

  #[test]
  fn transpile_bitshift_typescript() {
    // from https://github.com/denoland/deno/issues/14900
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.ts").unwrap();
    let source = r#"
for (let i = 0; i < testVariable >> 1; i++) callCount++;
  "#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::TypeScript,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .unwrap();
    let code = program
      .transpile(
        &allocator,
        &Default::default(),
        &TranspileModuleOptions::default(),
        &EmitOptions::default(),
      )
      .unwrap()
      .text;
    let expected =
      r#"for (let i = 0; i < testVariable >> 1; i++) callCount++;"#;
    assert_eq!(&code[..expected.len()], expected);
  }

  #[test]
  fn jsx_spread_works() {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.ts").unwrap();
    let source = r#"const A = () => {
  return <div>{...[]}</div>;
};"#;
    let allocator = Allocator::default();
    let mut parsed_source = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::Tsx,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .unwrap();
    assert!(
      parsed_source
        .transpile(
          &allocator,
          &Default::default(),
          &TranspileModuleOptions::default(),
          &EmitOptions::default()
        )
        .is_ok()
    );
  }

  #[test]
  #[ignore = "oxc reports no error for a legacy octal literal in a module (swc reported two strict mode errors)"]
  fn diagnostic_octal_and_leading_zero_num_literals() {
    assert_eq!(
      get_diagnostic("077"),
      [
        "SyntaxError: Legacy octal literals are not available when targeting ECMAScript 5 and higher",
        "  |",
        "1 | 077",
        "  | ~~~",
        "    at https://deno.land/x/mod.ts:1:1",
        "",
        "SyntaxError: Legacy octal escape is not permitted in strict mode",
        "  |",
        "1 | 077",
        "  | ~~~",
        "    at https://deno.land/x/mod.ts:1:1",
      ]
      .join("\n")
    );
    assert_eq!(
      get_diagnostic("099"),
      [
        "SyntaxError: Legacy decimal escape is not permitted in strict mode",
        "  |",
        "1 | 099",
        "  | ~~~",
        "    at https://deno.land/x/mod.ts:1:1",
      ]
      .join("\n")
    );
  }

  #[test]
  fn diagnostic_missing_brace() {
    assert_eq!(
      get_diagnostic("function test() {"),
      [
        "SyntaxError: Expected `}` but found `EOF`",
        "  |",
        "1 | function test() {",
        "  |                  ~",
        "    at https://deno.land/x/mod.ts:1:18",
      ]
      .join("\n"),
    );
  }

  #[test]
  fn diagnostic_nullish_coalescing_with_logical_op() {
    assert_eq!(
      get_diagnostic("null || undefined ?? 'foo';"),
      [
        "SyntaxError: Logical expressions and coalesce expressions cannot be mixed",
        "  |",
        "1 | null || undefined ?? 'foo';",
        "  | ~~~~~~~~~~~~~~~~~~~~~~~~~~",
        "    at https://deno.land/x/mod.ts:1:1",
      ]
      .join("\n")
    );
    assert_eq!(
      get_diagnostic("null && undefined ?? 'foo';"),
      [
        "SyntaxError: Logical expressions and coalesce expressions cannot be mixed",
        "  |",
        "1 | null && undefined ?? 'foo';",
        "  | ~~~~~~~~~~~~~~~~~~~~~~~~~~",
        "    at https://deno.land/x/mod.ts:1:1",
      ]
      .join("\n"),
    );
  }

  #[test]
  fn diagnostic_missing_init_in_using() {
    assert_eq!(
      get_diagnostic("using test"),
      [
        "SyntaxError: Using declarations must have an initializer.",
        "  |",
        "1 | using test",
        "  |       ~~~~",
        "    at https://deno.land/x/mod.ts:1:7",
      ]
      .join("\n")
    );
  }

  #[test]
  fn diagnostic_invalid_left_hand_side_of_assignment() {
    assert_eq!(
      get_diagnostic("(true ? a : b) = 1;"),
      [
        "SyntaxError: Cannot assign to this expression",
        "  |",
        "1 | (true ? a : b) = 1;",
        "  |  ~~~~~~~~~~~~",
        "    at https://deno.land/x/mod.ts:1:2",
      ]
      .join("\n")
    );
  }

  fn get_diagnostic(source: &str) -> String {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.ts").unwrap();
    let allocator = Allocator::default();
    let mut parsed_source = match parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::TypeScript,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    ) {
      Ok(parsed_source) => parsed_source,
      // unrecoverable syntax errors are reported when parsing
      Err(diagnostic) => return diagnostic.to_string(),
    };
    parsed_source
      .transpile(
        &allocator,
        &Default::default(),
        &TranspileModuleOptions::default(),
        &EmitOptions::default(),
      )
      .err()
      .unwrap()
      .to_string()
  }

  #[test]
  fn source_map_properly_encoded() {
    // Ref https://github.com/denoland/deno/issues/10936
    // Ref https://github.com/swc-project/swc/issues/3288#issuecomment-1117252904

    let allocator = Allocator::default();
    let mut p = parse_program(
      &allocator,
      ParseParams {
        specifier: ModuleSpecifier::parse("file:///Users/ib/dev/deno/foo.ts")
          .unwrap(),
        text: r#"export default function () {
    return "📣❓";
}"#
          .into(),
        media_type: MediaType::TypeScript,
        capture_tokens: true,
        scope_analysis: false,
        maybe_source_type: None,
      },
    )
    .unwrap();

    let transpiled = p
      .transpile(
        &allocator,
        &Default::default(),
        &TranspileModuleOptions::default(),
        &EmitOptions::default(),
      )
      .unwrap();
    let lines: Vec<&str> = transpiled.text.split('\n').collect();
    let last_line = lines.last().unwrap();
    let input = last_line
      .trim_start_matches("//# sourceMappingURL=data:application/json;base64,");
    base64::prelude::BASE64_STANDARD.decode(input).unwrap();
  }

  #[test]
  fn test_precompile_jsx() {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.tsx").unwrap();
    let source = r#"const a = <Foo><span>hello</span>foo<Bar><p><span  class="bar">asdf</span></p></Bar></Foo>;"#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::Tsx,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .unwrap();
    let transpile_options = TranspileOptions {
      jsx: Some(JsxRuntime::Precompile(JsxPrecompileOptions {
        automatic: JsxAutomaticOptions {
          development: false,
          import_source: None, // Should default to "react".
        },
        skip_elements: Some(vec!["p".to_string()]),
        dynamic_props: Some(vec!["class".to_string()]),
      })),
      ..Default::default()
    };
    let code = program
      .transpile(
        &allocator,
        &transpile_options,
        &TranspileModuleOptions::default(),
        &EmitOptions::default(),
      )
      .unwrap()
      .text;
    let expected1 = r#"import { jsx as _jsx, jsxTemplate as _jsxTemplate, jsxAttr as _jsxAttr } from "react/jsx-runtime";
const $$_tpl_2 = ["<span ", ">asdf</span>"];
const $$_tpl_1 = ["<span>hello</span>foo", ""];
const a = _jsx(Foo, { children: _jsxTemplate($$_tpl_1, _jsx(Bar, { children: _jsx("p", { children: _jsxTemplate($$_tpl_2, _jsxAttr("class", "bar")) }) })) });
"#;
    assert_eq!(&code[0..expected1.len()], expected1);
  }

  #[test]
  fn test_verbatim_module_syntax() {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.ts").unwrap();
    let source = r#"import type foo from "./foo.ts"; import bar from "./bar.ts"; import baz from "./baz.ts"; const b: baz = 1;"#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::TypeScript,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .unwrap();
    let transpile_options = TranspileOptions {
      verbatim_module_syntax: true,
      ..Default::default()
    };
    let code = program
      .transpile(
        &allocator,
        &transpile_options,
        &TranspileModuleOptions::default(),
        &EmitOptions::default(),
      )
      .unwrap()
      .text;
    let (code, source_map) = split_inline_source_map(&code);
    assert_eq!(
      code,
      "import bar from \"./bar.ts\";\nimport baz from \"./baz.ts\";\nconst b = 1;\n"
    );
    assert_eq!(source_map["sourcesContent"], serde_json::json!([source]));
  }

  #[test]
  fn test_inline_source_map_newline() {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.tsx").unwrap();
    let source = r#"{ const foo = "bar"; };"#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::Tsx,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .unwrap();
    let emit_options = EmitOptions {
      source_map: SourceMapOption::Inline,
      ..Default::default()
    };
    let emit_result = program
      .transpile(
        &allocator,
        &TranspileOptions::default(),
        &TranspileModuleOptions::default(),
        &emit_options,
      )
      .unwrap();
    let (code, source_map) = split_inline_source_map(&emit_result.text);
    assert_eq!(code, "{\n  const foo = \"bar\";\n}\n;\n");
    assert_eq!(
      source_map["sources"],
      serde_json::json!(["https://deno.land/x/mod.tsx"])
    );
    assert_eq!(emit_result.source_map, None);
  }

  #[test]
  fn test_source_map() {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.tsx").unwrap();
    let source = r#"{ const foo = "bar"; };"#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::Tsx,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .unwrap();
    let emit_options = EmitOptions {
      source_map: SourceMapOption::Separate,
      ..Default::default()
    };
    let emit_result = program
      .transpile(
        &allocator,
        &TranspileOptions::default(),
        &TranspileModuleOptions::default(),
        &emit_options,
      )
      .unwrap();
    assert_eq!(
      &emit_result.text,
      r#"{
  const foo = "bar";
}
;
"#
    );
    assert_source_map_eq(
      emit_result.source_map.as_deref().unwrap(),
      r#"{"version":3,"sources":["https://deno.land/x/mod.tsx"],"sourcesContent":["{ const foo = \"bar\"; };"],"names":[]}"#,
    );
  }

  #[test]
  fn test_source_map_base() {
    #[track_caller]
    fn run_test(file_name: &str, base: &str, expected: &str) {
      let specifier = ModuleSpecifier::parse(file_name).unwrap();
      let source = r#"{ const foo = "bar"; };"#;
      let allocator = Allocator::default();
      let mut program = parse_program(
        &allocator,
        ParseParams {
          specifier,
          text: source.into(),
          media_type: MediaType::Tsx,
          capture_tokens: false,
          maybe_source_type: None,
          scope_analysis: false,
        },
      )
      .unwrap();
      let emit_options = EmitOptions {
        source_map: SourceMapOption::Separate,
        source_map_base: Some(ModuleSpecifier::parse(base).unwrap()),
        ..Default::default()
      };
      let emit_result = program
        .transpile(
          &allocator,
          &TranspileOptions::default(),
          &TranspileModuleOptions::default(),
          &emit_options,
        )
        .unwrap();
      assert_eq!(
        &emit_result.text,
        r#"{
  const foo = "bar";
}
;
"#
      );
      assert_source_map_eq(
        &emit_result.source_map.unwrap(),
        &serde_json::json!({
          "version":3,
          "sources":[expected],
          "sourcesContent":["{ const foo = \"bar\"; };"],
          "names":[],
        })
        .to_string(),
      );
    }

    run_test(
      "https://deno.land/x/mod.tsx",
      "https://deno.land/x/",
      "mod.tsx",
    );
    run_test(
      "https://deno.land/x/mod.tsx",
      "https://deno.land/",
      "x/mod.tsx",
    );
    run_test(
      "https://deno.land/x/mod.tsx",
      "file:///home/user/",
      "https://deno.land/x/mod.tsx",
    );
    run_test(
      "https://deno.land/x/mod.tsx",
      "https://example.com/",
      "https://deno.land/x/mod.tsx",
    );
    run_test(
      "https://example.com/base/",
      "https://example.com/base/",
      // maybe not ideal, but this is ok
      "https://example.com/base/",
    );
    run_test("file:///example.ts", "file:///", "example.ts");
    run_test(
      "file:///sub_dir/example.ts",
      "file:///",
      "sub_dir/example.ts",
    );
    run_test(
      "file:///sub_dir/example.ts",
      "file:///sub_dir/",
      "example.ts",
    );
  }

  #[test]
  fn test_source_map_with_file() {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.tsx").unwrap();
    let source = r#"{ const foo = "bar"; };"#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::Tsx,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .unwrap();
    let emit_options = EmitOptions {
      source_map: SourceMapOption::Separate,
      source_map_file: Some("mod.tsx".to_owned()),
      ..Default::default()
    };
    let emit_result = program
      .transpile(
        &allocator,
        &TranspileOptions::default(),
        &TranspileModuleOptions::default(),
        &emit_options,
      )
      .unwrap();
    assert_eq!(
      &emit_result.text,
      r#"{
  const foo = "bar";
}
;
"#
    );
    assert_source_map_eq(
      emit_result.source_map.as_deref().unwrap(),
      r#"{"version":3,"file":"mod.tsx","sources":["https://deno.land/x/mod.tsx"],"sourcesContent":["{ const foo = \"bar\"; };"],"names":[]}"#,
    );
  }

  #[test]
  fn test_no_source_map() {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.tsx").unwrap();
    let source = r#"{ const foo = "bar"; };"#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::Tsx,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .unwrap();
    let emit_options = EmitOptions {
      source_map: SourceMapOption::None,
      ..Default::default()
    };
    let emit_result = program
      .transpile(
        &allocator,
        &TranspileOptions::default(),
        &TranspileModuleOptions::default(),
        &emit_options,
      )
      .unwrap();
    assert_eq!(
      &emit_result.text,
      r#"{
  const foo = "bar";
}
;
"#
    );
    assert_eq!(emit_result.source_map, None);
  }

  #[test]
  fn should_not_panic_with_scope_analysis() {
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.ts").unwrap();
    let source = r#"
const inspect: () => void = eval();

export function defaultFormatter(record: Record): string {
  for (let i = 0; i < 10; i++) {
    inspect(record);
  }
}

export function formatter(record: Record) {
}
"#;
    let allocator = Allocator::default();
    let mut program = parse_program(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::TypeScript,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: true,
      },
    )
    .unwrap();

    let emit_result = program.transpile(
      &allocator,
      &TranspileOptions::default(),
      &TranspileModuleOptions::default(),
      &EmitOptions::default(),
    );
    assert!(emit_result.is_ok());
  }

  #[test]
  fn test_source_map_separate() {
    let allocator = Allocator::default();
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.ts").unwrap();
    let source = "const a: number = 5;";
    let mut program = parse_module(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::TypeScript,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .unwrap();
    let transpiled_source = program
      .transpile(
        &allocator,
        &TranspileOptions::default(),
        &TranspileModuleOptions::default(),
        &EmitOptions {
          source_map: SourceMapOption::Separate,
          ..Default::default()
        },
      )
      .unwrap();
    assert!(transpiled_source.source_map.is_some());
    assert!(!transpiled_source.text.contains("sourceMappingURL"));
  }

  #[test]
  fn test_transpile_verbatim_module_syntax() {
    let allocator = Allocator::default();
    let specifier =
      ModuleSpecifier::parse("https://deno.land/x/mod.ts").unwrap();
    let source = r#"import type foo from "./foo.ts"; import bar from "./bar.ts"; import baz from "./baz.ts"; const b: baz = 1;"#;
    let mut program = parse_module(
      &allocator,
      ParseParams {
        specifier,
        text: source.into(),
        media_type: MediaType::TypeScript,
        capture_tokens: false,
        maybe_source_type: None,
        scope_analysis: false,
      },
    )
    .unwrap();
    let transpile_options = TranspileOptions {
      verbatim_module_syntax: true,
      ..Default::default()
    };
    let code = program
      .transpile(
        &allocator,
        &transpile_options,
        &TranspileModuleOptions::default(),
        &EmitOptions::default(),
      )
      .unwrap()
      .text;
    // type-only import should be removed
    assert!(!code.contains("foo"));
    // value imports should be preserved
    assert!(code.contains("bar"));
    assert!(code.contains("baz"));
  }
}
