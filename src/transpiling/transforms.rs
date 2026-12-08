// Copyright 2018-2024 the Deno authors. All rights reserved. MIT license.

use oxc::allocator::Allocator;
use oxc::allocator::ArenaVec;
use oxc::allocator::CloneIn;
use oxc::allocator::GetAllocator;
use oxc::allocator::TakeIn;
use oxc::ast::ast::*;
use oxc::ast::builder::AstBuilder;
use oxc::ast_visit::VisitMut;
use oxc::ast_visit::walk_mut;
use oxc::span::GetSpan;
use oxc::span::SPAN;
use oxc::syntax::operator::AssignmentOperator;

use crate::JSStrExt;

/// Transforms import declarations to variable declarations
/// with a dynamic import. This is used to provide import
/// declaration support in script contexts such as the Deno REPL.
pub struct ImportDeclsToVarDecls<'a> {
  ast: AstBuilder<'a>,
}

impl<'a> ImportDeclsToVarDecls<'a> {
  pub fn new(allocator: &'a Allocator) -> Self {
    Self {
      ast: AstBuilder::new(allocator),
    }
  }
}

impl<'a> VisitMut<'a> for ImportDeclsToVarDecls<'a> {
  fn visit_statements(
    &mut self,
    stmts: &mut oxc::allocator::Vec<'a, Statement<'a>>,
  ) {
    let mut new_stmts = ArenaVec::with_capacity_in(stmts.len(), &self.ast);
    for stmt in stmts.drain(..) {
      match stmt {
        Statement::ImportDeclaration(import_decl) => {
          if import_decl.import_kind.is_type() {
            // type-only import - remove entirely
            continue;
          }

          let source_value = import_decl.source.value.to_str_lossy();
          let with_clause = import_decl.with_clause.as_deref();

          // Side-effect only import: `import "./mod.ts"` -> `await import("./mod.ts")`
          if import_decl.specifiers.as_ref().is_none_or(|s| s.is_empty()) {
            let import_expr =
              self.create_await_import_expr(&source_value, with_clause);
            new_stmts.push(Statement::new_expression_statement(
              import_decl.span,
              import_expr,
              &self.ast,
            ));
            continue;
          }

          let specifiers = import_decl.specifiers.as_ref().unwrap();

          // Collect named/default imports for destructuring
          let mut props = ArenaVec::new_in(&self.ast);
          let mut namespace_name: Option<&str> = None;

          for specifier in specifiers {
            match specifier {
              ImportDeclarationSpecifier::ImportDefaultSpecifier(s) => {
                let key = PropertyKey::new_static_identifier(
                  SPAN, "default", &self.ast,
                );
                let value = BindingPattern::new_binding_identifier(
                  SPAN,
                  s.local.name.as_str(),
                  &self.ast,
                );
                props.push(BindingProperty::new(
                  SPAN, key, value, false, &self.ast,
                ));
              }
              ImportDeclarationSpecifier::ImportSpecifier(s) => {
                let imported_name = s.imported.name();
                let local_name = s.local.name.as_str();
                let shorthand = imported_name == local_name;
                let key = PropertyKey::new_static_identifier(
                  SPAN,
                  imported_name,
                  &self.ast,
                );
                let value = BindingPattern::new_binding_identifier(
                  SPAN, local_name, &self.ast,
                );
                props.push(BindingProperty::new(
                  SPAN, key, value, shorthand, &self.ast,
                ));
              }
              ImportDeclarationSpecifier::ImportNamespaceSpecifier(s) => {
                namespace_name = Some(s.local.name.as_str());
              }
            }
          }

          let import_expr =
            self.create_await_import_expr(&source_value, with_clause);

          let mut declarators = ArenaVec::new_in(&self.ast);

          if !props.is_empty() {
            let pattern =
              BindingPattern::new_object_pattern(SPAN, props, None, &self.ast);
            declarators.push(VariableDeclarator::new(
              SPAN,
              pattern,
              None,
              Some(import_expr.clone_in(self.ast.allocator())),
              false,
              &self.ast,
            ));
          }

          if let Some(ns_name) = namespace_name {
            let pattern =
              BindingPattern::new_binding_identifier(SPAN, ns_name, &self.ast);
            declarators.push(VariableDeclarator::new(
              SPAN,
              pattern,
              None,
              Some(import_expr),
              false,
              &self.ast,
            ));
          }

          if !declarators.is_empty() {
            let var_decl =
              Statement::from(Declaration::new_variable_declaration(
                import_decl.span,
                VariableDeclarationKind::Const,
                declarators,
                false,
                &self.ast,
              ));
            new_stmts.push(var_decl);
          }
        }
        _ => {
          new_stmts.push(stmt);
        }
      }
    }
    *stmts = new_stmts;

    // Visit children
    walk_mut::walk_statements(self, stmts);
  }
}

impl<'a> ImportDeclsToVarDecls<'a> {
  fn create_await_import_expr(
    &self,
    source: &str,
    with_clause: Option<&WithClause<'a>>,
  ) -> Expression<'a> {
    create_await_import_expr(&self.ast, source, with_clause)
  }
}

/// Strips export declarations and exports on named exports so the
/// code can be used in script contexts. This is useful for example
/// in the Deno REPL.
pub struct StripExports<'a> {
  ast: AstBuilder<'a>,
}

impl<'a> StripExports<'a> {
  pub fn new(allocator: &'a Allocator) -> Self {
    Self {
      ast: AstBuilder::new(allocator),
    }
  }
}

impl<'a> VisitMut<'a> for StripExports<'a> {
  fn visit_statements(
    &mut self,
    stmts: &mut oxc::allocator::Vec<'a, Statement<'a>>,
  ) {
    let mut new_stmts = ArenaVec::with_capacity_in(stmts.len(), &self.ast);
    for stmt in stmts.drain(..) {
      match stmt {
        Statement::ExportAllDeclaration(export_all) => {
          let source_value = export_all.source.value.to_str_lossy();
          let import_expr = self.create_await_import_expr(
            &source_value,
            export_all.with_clause.as_deref(),
          );
          new_stmts.push(Statement::new_expression_statement(
            SPAN,
            import_expr,
            &self.ast,
          ));
        }
        Statement::ExportFromDeclaration(export_from) => {
          let source_value = export_from.source.value.to_str_lossy();
          let import_expr = self.create_await_import_expr(
            &source_value,
            export_from.with_clause.as_deref(),
          );
          new_stmts.push(Statement::new_expression_statement(
            SPAN,
            import_expr,
            &self.ast,
          ));
        }
        Statement::ExportDeclaration(export_decl) => {
          new_stmts.push(Statement::from(export_decl.unbox().declaration));
        }
        Statement::ExportNamedDeclaration(_) => {
          // `export { test }` -> remove entirely
        }
        Statement::ExportDefaultDeclaration(export_default) => {
          match export_default.unbox().declaration {
            ExportDefaultDeclarationKind::FunctionDeclaration(func) => {
              if func.id.is_some() {
                new_stmts.push(Statement::FunctionDeclaration(func));
              }
            }
            ExportDefaultDeclarationKind::ClassDeclaration(class) => {
              if class.id.is_some() {
                new_stmts.push(Statement::ClassDeclaration(class));
              }
            }
            ExportDefaultDeclarationKind::TSInterfaceDeclaration(_) => {
              // type only - discard
            }
            kind => {
              // `export default <expr>` -> `<expr>;`
              // ExportDefaultDeclarationKind inherits Expression variants,
              // so all remaining variants are expressions.
              if kind.is_expression() {
                let expr = kind.into_expression();
                new_stmts.push(Statement::new_expression_statement(
                  SPAN, expr, &self.ast,
                ));
              }
            }
          }
        }
        _ => {
          new_stmts.push(stmt);
        }
      }
    }
    *stmts = new_stmts;
    // Don't recurse into nested scopes - only strip top-level exports
  }
}

impl<'a> StripExports<'a> {
  fn create_await_import_expr(
    &self,
    source: &str,
    with_clause: Option<&WithClause<'a>>,
  ) -> Expression<'a> {
    create_await_import_expr(&self.ast, source, with_clause)
  }
}

/// Creates `await import("<source>")`, carrying over any import attributes as
/// the dynamic import's `{ with: { ... } }` options object.
fn create_await_import_expr<'a>(
  ast: &AstBuilder<'a>,
  source: &str,
  with_clause: Option<&WithClause<'a>>,
) -> Expression<'a> {
  let source_in_alloc =
    oxc::allocator::StringBuilder::from_str_in(source, ast.allocator())
      .into_str();
  let import_arg =
    Expression::new_string_literal(SPAN, source_in_alloc, None, ast);
  let options = with_clause
    .filter(|with_clause| !with_clause.with_entries.is_empty())
    .map(|with_clause| {
      let mut attributes = ArenaVec::new_in(ast);
      for attribute in &with_clause.with_entries {
        let key = match &attribute.key {
          ImportAttributeKey::Identifier(ident) => {
            PropertyKey::new_static_identifier(SPAN, ident.name, ast)
          }
          ImportAttributeKey::StringLiteral(str_) => {
            PropertyKey::new_static_string_literal(SPAN, str_.value, None, ast)
          }
        };
        attributes.push(ObjectPropertyKind::new_object_property(
          SPAN,
          PropertyKind::Init,
          key,
          Expression::new_string_literal(
            SPAN,
            attribute.value.value,
            None,
            ast,
          ),
          false,
          false,
          ast,
        ));
      }
      let mut properties = ArenaVec::new_in(ast);
      properties.push(ObjectPropertyKind::new_object_property(
        SPAN,
        PropertyKind::Init,
        PropertyKey::new_static_identifier(SPAN, "with", ast),
        Expression::new_object_expression(SPAN, attributes, ast),
        false,
        false,
        ast,
      ));
      Expression::new_object_expression(SPAN, properties, ast)
    });
  let import_call =
    Expression::new_import_expression(SPAN, import_arg, options, None, ast);
  Expression::new_await_expression(SPAN, import_call, ast)
}

/// Converts the module declarations that are allowed in a CommonJS script
/// (`export import x = ...` and `export = ...`) so that the program can be
/// transformed as a script:
///
/// - `export import x = require("./x")` -> `import x = require("./x"); exports.x = x;`
///   (the import equals is then lowered to `const x = require("./x")` by the
///   TypeScript transform)
///
/// `export = x` is lowered to `module.exports = x` by the TypeScript transform
/// when the program is a script, so it is left alone.
pub struct CjsScriptExports<'a> {
  ast: AstBuilder<'a>,
}

impl<'a> CjsScriptExports<'a> {
  pub fn new(allocator: &'a Allocator) -> Self {
    Self {
      ast: AstBuilder::new(allocator),
    }
  }

  pub fn transform(&self, program: &mut Program<'a>) {
    let stmts = &mut program.body;
    let mut new_stmts = ArenaVec::with_capacity_in(stmts.len(), &self.ast);
    for stmt in stmts.drain(..) {
      match stmt {
        Statement::ExportDeclaration(export_decl)
          if matches!(
            export_decl.declaration,
            Declaration::TSImportEqualsDeclaration(_)
          ) =>
        {
          let Declaration::TSImportEqualsDeclaration(import_equals) =
            export_decl.unbox().declaration
          else {
            unreachable!()
          };
          let is_type = import_equals.import_kind.is_type();
          let name = import_equals.id.name;
          new_stmts.push(self.require_import_equals_to_const(import_equals));
          if !is_type {
            // exports.name = name;
            let exports_member = Expression::new_static_member_expression(
              SPAN,
              Expression::new_identifier(SPAN, "exports", &self.ast),
              IdentifierName::new(SPAN, name, &self.ast),
              false,
              &self.ast,
            );
            let Expression::StaticMemberExpression(member) = exports_member
            else {
              unreachable!()
            };
            let assignment = Expression::new_assignment_expression(
              SPAN,
              AssignmentOperator::Assign,
              AssignmentTarget::StaticMemberExpression(member),
              Expression::new_identifier(SPAN, name, &self.ast),
              &self.ast,
            );
            new_stmts.push(Statement::new_expression_statement(
              SPAN, assignment, &self.ast,
            ));
          }
        }
        Statement::TSImportEqualsDeclaration(import_equals) => {
          new_stmts.push(self.require_import_equals_to_const(import_equals));
        }
        stmt => new_stmts.push(stmt),
      }
    }
    *stmts = new_stmts;
    program.source_type = program.source_type.with_script(true);
  }

  /// Converts `import x = require("mod")` to `const x = require("mod")`.
  ///
  /// oxc's transformer removes an `import x = require()` whose binding is
  /// unused, like tsc, but swc kept it so the required module's side effects
  /// run, which CommonJS code in Deno relies on. Type-only imports and
  /// entity name aliases (`import x = A.B`) are left to the transformer.
  fn require_import_equals_to_const(
    &self,
    import_equals: oxc::allocator::Box<'a, TSImportEqualsDeclaration<'a>>,
  ) -> Statement<'a> {
    if import_equals.import_kind.is_type()
      || !matches!(
        import_equals.module_reference,
        TSModuleReference::ExternalModuleReference(_)
      )
    {
      return Statement::TSImportEqualsDeclaration(import_equals);
    }
    let import_equals = import_equals.unbox();
    let TSModuleReference::ExternalModuleReference(reference) =
      import_equals.module_reference
    else {
      unreachable!()
    };
    let specifier = reference.unbox().expression;
    let require = Expression::new_call_expression(
      SPAN,
      Expression::new_identifier(SPAN, "require", &self.ast),
      None,
      [Argument::StringLiteral(oxc::allocator::Box::new_in(
        specifier, &self.ast,
      ))],
      false,
      &self.ast,
    );
    let declarator = VariableDeclarator::new(
      SPAN,
      BindingPattern::BindingIdentifier(oxc::allocator::Box::new_in(
        import_equals.id,
        &self.ast,
      )),
      None,
      Some(require),
      false,
      &self.ast,
    );
    Statement::from(Declaration::new_variable_declaration(
      import_equals.span,
      VariableDeclarationKind::Const,
      [declarator],
      false,
      &self.ast,
    ))
  }
}

/// Replaces TypeScript types that are the body of a label (ex.
/// `label: interface A {}`) with an empty statement, like swc did. oxc's
/// transformer only removes them from statement lists and the bodies of
/// other statements.
pub struct RemoveLabeledTypes<'a> {
  ast: AstBuilder<'a>,
}

impl<'a> RemoveLabeledTypes<'a> {
  pub fn new(allocator: &'a Allocator) -> Self {
    Self {
      ast: AstBuilder::new(allocator),
    }
  }
}

impl<'a> VisitMut<'a> for RemoveLabeledTypes<'a> {
  fn visit_labeled_statement(&mut self, it: &mut LabeledStatement<'a>) {
    let is_type = match &it.body {
      Statement::TSTypeAliasDeclaration(_)
      | Statement::TSInterfaceDeclaration(_) => true,
      body => body.as_declaration().is_some_and(|d| d.declare()),
    };
    if is_type {
      it.body = Statement::new_empty_statement(it.body.span(), &self.ast);
    } else {
      walk_mut::walk_labeled_statement(self, it);
    }
  }
}

/// Moves the instance field initializers of classes with parameter properties
/// into the constructor, after the parameter property assignments, like swc
/// and tsc did.
///
/// oxc keeps field initializers in the class body, where they run before the
/// constructor assigns the parameter properties, so an initializer reading
/// one (`doubled = this.p * 2; constructor(public p) {}`) would see
/// `undefined`.
///
/// This runs before oxc's TypeScript transform, which then inserts the
/// parameter property assignments at the same place, before these.
///
/// The field declarations stay in the class body without their initializers.
/// A computed key is assigned to a temporary variable in the declaration so it
/// is only evaluated once: `[k()] = 1` becomes `[_key = k()];` and
/// `this[_key] = 1;`.
pub struct HoistFieldInitializers<'a> {
  ast: AstBuilder<'a>,
  source_text: &'a str,
  /// Temporary variables to declare in each enclosing scope a `var` can be
  /// declared in.
  var_scopes: Vec<Vec<&'a str>>,
  next_temp_var: usize,
}

impl<'a> HoistFieldInitializers<'a> {
  pub fn new(allocator: &'a Allocator, source_text: &'a str) -> Self {
    Self {
      ast: AstBuilder::new(allocator),
      source_text,
      var_scopes: Vec::new(),
      next_temp_var: 0,
    }
  }

  /// Declares the temporary variables of the innermost var scope at the end
  /// of its statements (they're hoisted).
  fn pop_var_scope(&mut self, stmts: &mut ArenaVec<'a, Statement<'a>>) {
    let names = self.var_scopes.pop().unwrap();
    if names.is_empty() {
      return;
    }
    let declarators = ArenaVec::from_iter_in(
      names.into_iter().map(|name| {
        VariableDeclarator::new(
          SPAN,
          BindingPattern::new_binding_identifier(SPAN, name, &self.ast),
          None,
          None,
          false,
          &self.ast,
        )
      }),
      &self.ast,
    );
    stmts.push(Statement::from(Declaration::new_variable_declaration(
      SPAN,
      VariableDeclarationKind::Var,
      declarators,
      false,
      &self.ast,
    )));
  }

  /// Creates a temporary variable in the innermost var scope.
  fn create_temp_var(&mut self) -> &'a str {
    let name = loop {
      let name = match self.next_temp_var {
        0 => "_key".to_string(),
        n => format!("_key{n}"),
      };
      self.next_temp_var += 1;
      // conservatively avoid any name in the source
      if !self.source_text.contains(name.as_str()) {
        break self.ast.allocator().alloc_str(&name);
      }
    };
    self.var_scopes.last_mut().unwrap().push(name);
    name
  }

  fn hoist_field_initializers(&mut self, class: &mut Class<'a>) {
    if class.declare {
      return;
    }
    let has_parameter_properties = class.body.body.iter().any(|element| {
      matches!(element, ClassElement::MethodDefinition(method)
        if method.kind.is_constructor()
          && method.value.body.is_some()
          && method.value.params.items.iter().any(|p| p.has_modifier()))
    });
    if !has_parameter_properties {
      return;
    }

    let mut assignments = Vec::new();
    for element in class.body.body.iter_mut() {
      let ClassElement::PropertyDefinition(prop) = element else {
        continue;
      };
      if prop.r#static || prop.declare || prop.value.is_none() {
        continue;
      }
      let member = match &mut prop.key {
        PropertyKey::StaticIdentifier(ident) => {
          MemberExpression::new_static_member_expression(
            SPAN,
            Expression::new_this_expression(SPAN, &self.ast),
            IdentifierName::new(SPAN, ident.name, &self.ast),
            false,
            &self.ast,
          )
        }
        PropertyKey::PrivateIdentifier(ident) => {
          MemberExpression::new_private_field_expression(
            SPAN,
            Expression::new_this_expression(SPAN, &self.ast),
            PrivateIdentifier::new(SPAN, ident.name, &self.ast),
            false,
            &self.ast,
          )
        }
        PropertyKey::StaticStringLiteral(lit) => {
          MemberExpression::new_computed_member_expression(
            SPAN,
            Expression::new_this_expression(SPAN, &self.ast),
            Expression::StringLiteral(lit.clone_in(self.ast.allocator())),
            false,
            &self.ast,
          )
        }
        PropertyKey::StaticNumericLiteral(lit) => {
          MemberExpression::new_computed_member_expression(
            SPAN,
            Expression::new_this_expression(SPAN, &self.ast),
            Expression::NumericLiteral(lit.clone_in(self.ast.allocator())),
            false,
            &self.ast,
          )
        }
        PropertyKey::StaticBigIntLiteral(lit) => {
          MemberExpression::new_computed_member_expression(
            SPAN,
            Expression::new_this_expression(SPAN, &self.ast),
            Expression::BigIntLiteral(lit.clone_in(self.ast.allocator())),
            false,
            &self.ast,
          )
        }
        key => {
          let key = key.to_expression_mut();
          // `[k()]` -> `[_key = k()]`
          let name = self.create_temp_var();
          let value = key.take_in(&self.ast);
          *key = Expression::new_assignment_expression(
            SPAN,
            AssignmentOperator::Assign,
            AssignmentTarget::new_assignment_target_identifier(
              SPAN, name, &self.ast,
            ),
            value,
            &self.ast,
          );
          MemberExpression::new_computed_member_expression(
            SPAN,
            Expression::new_this_expression(SPAN, &self.ast),
            Expression::new_identifier(SPAN, name, &self.ast),
            false,
            &self.ast,
          )
        }
      };
      let value = prop.value.take().unwrap();
      assignments.push(Statement::new_expression_statement(
        SPAN,
        Expression::new_assignment_expression(
          SPAN,
          AssignmentOperator::Assign,
          AssignmentTarget::from(member),
          value,
          &self.ast,
        ),
        &self.ast,
      ));
    }
    if assignments.is_empty() {
      return;
    }

    let constructor_body = class
      .body
      .body
      .iter_mut()
      .find_map(|element| match element {
        ClassElement::MethodDefinition(method)
          if method.kind.is_constructor() =>
        {
          method.value.body.as_deref_mut()
        }
        _ => None,
      })
      .unwrap();
    // after the `super()` call, where oxc puts the parameter properties
    let position = constructor_body
      .statements
      .iter()
      .position(|stmt| {
        matches!(stmt, Statement::ExpressionStatement(stmt)
          if stmt.expression.is_super_call_expression())
      })
      .map_or(0, |index| index + 1);
    constructor_body
      .statements
      .splice(position..position, assignments);
  }
}

impl<'a> VisitMut<'a> for HoistFieldInitializers<'a> {
  fn visit_program(&mut self, it: &mut Program<'a>) {
    self.var_scopes.push(Vec::new());
    walk_mut::walk_program(self, it);
    self.pop_var_scope(&mut it.body);
  }

  fn visit_function_body(&mut self, it: &mut FunctionBody<'a>) {
    self.var_scopes.push(Vec::new());
    walk_mut::walk_function_body(self, it);
    self.pop_var_scope(&mut it.statements);
  }

  fn visit_static_block(&mut self, it: &mut StaticBlock<'a>) {
    self.var_scopes.push(Vec::new());
    walk_mut::walk_static_block(self, it);
    self.pop_var_scope(&mut it.body);
  }

  fn visit_ts_module_block(&mut self, it: &mut TSModuleBlock<'a>) {
    self.var_scopes.push(Vec::new());
    walk_mut::walk_ts_module_block(self, it);
    self.pop_var_scope(&mut it.body);
  }

  fn visit_class(&mut self, it: &mut Class<'a>) {
    walk_mut::walk_class(self, it);
    self.hoist_field_initializers(it);
  }
}

#[cfg(test)]
mod test {
  use oxc::allocator::Allocator;
  use oxc::codegen::Codegen;
  use oxc::parser::Parser;
  use oxc::span::SourceType;
  use pretty_assertions::assert_eq;

  use super::*;

  #[track_caller]
  fn test_transform_import(src: &str, expected_output: &str) {
    let allocator = Allocator::default();
    let mut transform = ImportDeclsToVarDecls::new(&allocator);
    run_transform(&allocator, &mut transform, src, expected_output);
  }

  #[track_caller]
  fn test_transform_strip(src: &str, expected_output: &str) {
    let allocator = Allocator::default();
    let mut transform = StripExports::new(&allocator);
    run_transform(&allocator, &mut transform, src, expected_output);
  }

  #[track_caller]
  fn run_transform<'a>(
    allocator: &'a Allocator,
    transform: &mut impl VisitMut<'a>,
    src: &str,
    expected_output: &str,
  ) {
    let source_type = SourceType::tsx();
    let src_in_arena = allocator.alloc_str(src);
    let mut ret = Parser::new(allocator, src_in_arena, source_type).parse();
    transform.visit_program(&mut ret.program);
    let output = Codegen::new().build(&ret.program).code;
    let output = output.trim_end();
    assert_eq!(output, expected_output);
  }

  // === ImportDeclsToVarDecls tests ===

  #[test]
  fn test_downlevel_imports_type_only() {
    test_transform_import(r#"import type { test } from "./mod.ts";"#, "");
  }

  #[test]
  fn test_downlevel_imports_specifier_only() {
    test_transform_import(
      r#"import "./mod.ts";"#,
      r#"await import("./mod.ts");"#,
    );
    test_transform_import(
      r#"import {} from "./mod.ts";"#,
      r#"await import("./mod.ts");"#,
    );
  }

  #[test]
  fn test_downlevel_imports_default() {
    test_transform_import(
      r#"import mod from "./mod.ts";"#,
      r#"const { default: mod } = await import("./mod.ts");"#,
    );
  }

  #[test]
  fn test_downlevel_imports_named() {
    test_transform_import(
      r#"import { A } from "./mod.ts";"#,
      r#"const { A } = await import("./mod.ts");"#,
    );
    test_transform_import(
      r#"import { A, B, C } from "./mod.ts";"#,
      r#"const { A, B, C } = await import("./mod.ts");"#,
    );
    test_transform_import(
      r#"import { A as LocalA, B, C as LocalC } from "./mod.ts";"#,
      r#"const { A: LocalA, B, C: LocalC } = await import("./mod.ts");"#,
    );
  }

  #[test]
  fn test_downlevel_imports_namespace() {
    test_transform_import(
      r#"import * as mod from "./mod.ts";"#,
      r#"const mod = await import("./mod.ts");"#,
    );
  }

  #[test]
  fn test_downlevel_imports_mixed() {
    test_transform_import(
      r#"import myDefault, { A, B as LocalB } from "./mod.ts";"#,
      r#"const { default: myDefault, A, B: LocalB } = await import("./mod.ts");"#,
    );
    test_transform_import(
      r#"import myDefault, * as mod from "./mod.ts";"#,
      r#"const { default: myDefault } = await import("./mod.ts"), mod = await import("./mod.ts");"#,
    );
  }

  #[test]
  fn test_downlevel_imports_assertions() {
    test_transform_import(
      r#"import data from "./mod.json" with { type: "json" };"#,
      r#"const { default: data } = await import("./mod.json", { with: { type: "json" } });"#,
    );
  }

  // === StripExports tests ===

  #[test]
  fn test_strip_exports_export_all() {
    test_transform_strip(
      r#"export * from "./test.ts";"#,
      r#"await import("./test.ts");"#,
    );
  }

  #[test]
  fn test_strip_exports_export_named() {
    test_transform_strip(
      r#"export { test } from "./test.ts";"#,
      r#"await import("./test.ts");"#,
    );
    test_transform_strip(r#"export { test };"#, "");
  }

  #[test]
  fn test_strip_exports_assertions() {
    test_transform_strip(
      r#"export { default as data } from "./mod.json" with { type: "json" };"#,
      r#"await import("./mod.json", { with: { type: "json" } });"#,
    );
  }

  #[test]
  fn test_strip_exports_export_all_assertions() {
    test_transform_strip(
      r#"export * from "./mod.json" with { type: "json" };"#,
      r#"await import("./mod.json", { with: { type: "json" } });"#,
    );
  }

  #[test]
  fn test_strip_exports_export_default_expr() {
    test_transform_strip("export default 5;", "5;");
  }

  #[test]
  fn test_strip_exports_export_default_decl_name() {
    test_transform_strip("export default class Test {}", "class Test {}");
    test_transform_strip(
      "export default function test() {}",
      "function test() {}",
    );
  }

  #[test]
  fn test_strip_exports_export_default_decl_no_name() {
    test_transform_strip("export default class {}", "");
    test_transform_strip("export default function() {}", "");
  }

  #[test]
  fn test_strip_exports_export_named_decls() {
    test_transform_strip("export class Test {}", "class Test {}");
    test_transform_strip("export function test() {}", "function test() {}");
    test_transform_strip("export enum Test {}", "enum Test {}");
    test_transform_strip("export namespace Test {}", "namespace Test {}");
  }

  #[test]
  fn test_strip_exports_not_in_namespace() {
    test_transform_strip(
      "namespace Test { export class Test {} }",
      "namespace Test {\n\texport class Test {}\n}",
    );
  }
}
