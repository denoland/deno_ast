// Copyright 2018-2024 the Deno authors. All rights reserved. MIT license.

//! Adjusts comments so oxc's codegen prints them like swc did.
//!
//! oxc's codegen prints a leading comment where it prints the node starting at
//! the comment's `attached_to` position, so it doesn't print:
//! - The file's header comments when a transform removes the first statement
//!   (ex. an `import type`), which lost license headers.
//! - Comments before the `}` of a block.
//!
//! swc printed both. Codegen does print legal comments whose node is missing,
//! before the next statement or at the end of the block, so these comments
//! are marked as legal.
//!
//! Like swc, the comments of other removed statements (ex. the JSDoc of an
//! interface) are dropped rather than printed above an unrelated statement.

use oxc::ast::Comment;
use oxc::ast::CommentContent;
use oxc::ast::CommentKind;
use oxc::ast::ast::*;
use oxc::ast_visit::Visit;
use oxc::ast_visit::walk;
use oxc::span::GetSpan;

use crate::emit::TrailingComment;
use crate::emit::is_line_terminator;
use crate::emit::line_starts;
use std::collections::HashSet;

/// Positions comments can be attached to in the program before it's
/// transformed.
pub(super) struct CommentAnchors {
  /// Start of the first statement.
  first_statement_start: Option<u32>,
  /// Positions of the `}` ending statement lists.
  statement_list_ends: HashSet<u32>,
}

impl CommentAnchors {
  pub fn collect(program: &Program<'_>) -> Self {
    let mut collector = AnchorCollector {
      anchors: CommentAnchors {
        first_statement_start: program.body.first().map(|s| s.span().start),
        statement_list_ends: HashSet::new(),
      },
    };
    collector.visit_program(program);
    collector.anchors
  }

  /// Prepares the comments of the transformed program for codegen.
  pub fn prepare_comments(self, program: &mut Program<'_>) {
    if program.comments.is_empty() {
      return;
    }
    // whether the first statement, with the header comments, was removed
    let orphaned_header_start = self.first_statement_start.filter(|start| {
      program
        .body
        .first()
        .is_none_or(|first| first.span().start != *start)
    });

    for comment in program.comments.iter_mut() {
      if comment.is_pure() || comment.is_no_side_effects() {
        continue;
      }
      // Codegen reindents each line of a multi-line block comment, which
      // loses the alignment of JSDoc's `*`s. It prints a single-line block
      // comment as is, like swc did.
      if comment.kind == CommentKind::MultiLineBlock {
        comment.kind = CommentKind::SingleLineBlock;
      }
      if comment.is_leading()
        && !comment.is_legal()
        && (orphaned_header_start == Some(comment.attached_to)
          || self.statement_list_ends.contains(&comment.attached_to))
      {
        mark_preserved_when_orphaned(comment);
      }
    }
  }
}

fn mark_preserved_when_orphaned(comment: &mut Comment) {
  comment.content = if comment.content == CommentContent::Jsdoc {
    CommentContent::JsdocLegal
  } else {
    CommentContent::Legal
  };
}

struct AnchorCollector {
  anchors: CommentAnchors,
}

impl AnchorCollector {
  fn add_statement_list_end(&mut self, span: oxc::span::Span) {
    if span.end > span.start {
      self.anchors.statement_list_ends.insert(span.end - 1);
    }
  }
}

impl<'a> Visit<'a> for AnchorCollector {
  // comments in ambient declarations are removed with them
  fn visit_ts_namespace_declaration(
    &mut self,
    it: &TSNamespaceDeclaration<'a>,
  ) {
    if !it.declare {
      walk::walk_ts_namespace_declaration(self, it);
    }
  }

  fn visit_ts_global_declaration(&mut self, _it: &TSGlobalDeclaration<'a>) {}

  fn visit_ts_external_module_declaration(
    &mut self,
    _it: &TSExternalModuleDeclaration<'a>,
  ) {
  }

  fn visit_block_statement(&mut self, it: &BlockStatement<'a>) {
    self.add_statement_list_end(it.span);
    walk::walk_block_statement(self, it);
  }

  fn visit_function_body(&mut self, it: &FunctionBody<'a>) {
    self.add_statement_list_end(it.span);
    walk::walk_function_body(self, it);
  }

  fn visit_static_block(&mut self, it: &StaticBlock<'a>) {
    self.add_statement_list_end(it.span);
    walk::walk_static_block(self, it);
  }
}

/// Collects the comments that end a source line after code, like
/// `const a = 1; // one`.
///
/// oxc's codegen doesn't print trailing comments, but swc did. They are
/// appended to the generated line holding the last code from their source
/// line, using the source map, which keeps them next to that code and doesn't
/// move any mapped position.
pub(super) fn collect_trailing_comments<'a>(
  program: &Program<'a>,
) -> Vec<TrailingComment<'a>> {
  let source_text = program.source_text;
  let candidates = program
    .comments
    .iter()
    .filter(|comment| !comment.is_leading() && !comment.is_annotation())
    .filter_map(|comment| {
      let text = comment.span.source_text(source_text);
      let start = comment.span.start as usize;
      let end = comment.span.end as usize;
      let line_start = source_text[..start]
        .rfind(is_line_terminator)
        .map_or(0, |i| {
          i + source_text[i..].chars().next().unwrap().len_utf8()
        });
      let line_end = source_text[end..]
        .find(is_line_terminator)
        .map_or(source_text.len(), |i| end + i);
      // after code and the last thing on its line
      (!text.contains(is_line_terminator)
        && !source_text[line_start..start].trim().is_empty()
        && source_text[end..line_end].trim().is_empty())
      .then_some((comment.span, text))
    })
    .collect::<Vec<_>>();
  if candidates.is_empty() {
    return Vec::new();
  }

  let mut finder = TextSpanningNodes {
    multi_line_templates: Vec::new(),
    has_jsx: false,
  };
  finder.visit_program(program);
  // Generated lines may end in JSX text, where a comment would be text.
  if finder.has_jsx {
    return Vec::new();
  }

  let line_starts = line_starts(source_text);
  candidates
    .into_iter()
    // a comment in a multi-line template's `${}` would end up in its text
    .filter(|(span, _)| {
      !finder
        .multi_line_templates
        .iter()
        .any(|template| template.start < span.start && span.end < template.end)
    })
    .map(|(span, text)| TrailingComment {
      source_line: (line_starts.partition_point(|&s| s <= span.start as usize)
        - 1) as u32,
      text,
    })
    .collect()
}

struct TextSpanningNodes {
  multi_line_templates: Vec<oxc::span::Span>,
  has_jsx: bool,
}

impl<'a> Visit<'a> for TextSpanningNodes {
  fn visit_template_literal(&mut self, it: &TemplateLiteral<'a>) {
    if it.quasis.len() > 1
      && it
        .quasis
        .iter()
        .any(|quasi| quasi.value.raw.as_str().contains(is_line_terminator))
    {
      self.multi_line_templates.push(it.span);
    }
    walk::walk_template_literal(self, it);
  }

  fn visit_jsx_element(&mut self, _it: &JSXElement<'a>) {
    self.has_jsx = true;
  }

  fn visit_jsx_fragment(&mut self, _it: &JSXFragment<'a>) {
    self.has_jsx = true;
  }
}
