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
use oxc::span::GetSpanMut;

use crate::emit::InlineComment;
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
      // ignoring the statements transforms inserted, which have no span
      program
        .body
        .iter()
        .find(|stmt| stmt.span() != oxc::span::SPAN)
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

    move_header_above_inserted_statements(program, orphaned_header_start);
  }
}

/// Moves the file's header comments above the helpers inlined at the start
/// of the program (ex. the legacy decorator helpers), so a license header
/// stays at the top of the file, after any directives.
///
/// The header is the comments before the first statement up to the last
/// one that is legal, belonged to a removed first statement, or is followed
/// by a blank line. The others document the statement and stay with it.
fn move_header_above_inserted_statements(
  program: &mut Program<'_>,
  orphaned_header_start: Option<u32>,
) {
  // the inlined helpers have no span. Like swc, other inserted statements
  // (ex. the JSX runtime's import) stay above the header.
  let inserted_count = program
    .body
    .iter()
    .take_while(|stmt| {
      stmt.span() == oxc::span::SPAN
        && matches!(stmt, Statement::FunctionDeclaration(_))
    })
    .count();
  if inserted_count == 0 {
    return;
  }
  let Some(next_start) =
    program.body.get(inserted_count).map(|s| s.span().start)
  else {
    return;
  };
  let source_text = program.source_text;
  let candidates = program
    .comments
    .iter()
    .enumerate()
    .filter(|(_, comment)| {
      comment.is_leading()
        && !comment.is_annotation()
        && comment.span.end <= next_start
        && (comment.attached_to == next_start
          || Some(comment.attached_to) == orphaned_header_start)
    })
    .map(|(index, _)| index)
    .collect::<Vec<_>>();
  let ends_header = |position: usize| {
    let comment = &program.comments[candidates[position]];
    let following_start = candidates
      .get(position + 1)
      .map_or(next_start, |&index| program.comments[index].span.start);
    comment.is_legal()
      || comment.attached_to != next_start
      || source_text
        .get(comment.span.end as usize..following_start as usize)
        .is_some_and(has_blank_line)
  };
  let Some(last) = (0..candidates.len()).rev().find(|&i| ends_header(i)) else {
    return;
  };
  let header = &candidates[..=last];
  let anchor = program.comments[header[0]].span.start;
  for &index in header {
    program.comments[index].attached_to = anchor;
  }
  // An empty span has no source mapping, so this only prints the header
  // before the first inserted statement.
  *program.body[0].span_mut() = oxc::span::Span::empty(anchor);
}

/// Whether the text between two comments, or a comment and its statement,
/// contains an empty line.
fn has_blank_line(text: &str) -> bool {
  line_starts(text).len() > 2 && text.chars().all(char::is_whitespace)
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

/// Collects the comments oxc's codegen doesn't print, but swc did:
/// - Comments that end a source line after code, like `const a = 1; // one`.
///   They are appended to the generated line holding the last code from
///   their source line.
/// - Other comments inside a line (ex. before a call argument or array
///   element, or `a /*: T */`). They are inserted next to the code they're
///   attached to, unless codegen printed them.
///
/// Both are placed using the source map (see `emit_with_trailing_comments`).
pub(super) fn collect_comments_to_reinsert<'a>(
  program: &Program<'a>,
) -> (Vec<TrailingComment<'a>>, Vec<InlineComment<'a>>) {
  let source_text = program.source_text;
  let mut trailing = Vec::new();
  let mut inline = Vec::new();
  for comment in program.comments.iter() {
    // Codegen prints these in a canonical form, and legal comments (also the
    // ones `prepare_comments` marked) before the next statement when it
    // doesn't print them where they are.
    if comment.is_pure() || comment.is_no_side_effects() || comment.is_legal() {
      continue;
    }
    let text = comment.span.source_text(source_text);
    if !text.starts_with("//") && !text.starts_with("/*") {
      // an HTML-like comment
      continue;
    }
    if comment.is_leading() {
      inline.push(InlineComment {
        start: comment.span.start,
        text,
        leading_anchor: Some(comment.attached_to),
      });
      continue;
    }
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
    if !text.contains(is_line_terminator)
      && !source_text[line_start..start].trim().is_empty()
      && source_text[end..line_end].trim().is_empty()
    {
      trailing.push((comment.span, text));
    } else {
      inline.push(InlineComment {
        start: comment.span.start,
        text,
        leading_anchor: None,
      });
    }
  }
  if trailing.is_empty() && inline.is_empty() {
    return (Vec::new(), Vec::new());
  }

  let mut finder = TextSpanningNodes {
    multi_line_templates: Vec::new(),
    has_jsx: false,
  };
  finder.visit_program(program);
  // Generated lines may end in JSX text, where a comment would be text.
  if finder.has_jsx {
    return (Vec::new(), Vec::new());
  }

  let line_starts = line_starts(source_text);
  let trailing = trailing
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
    .collect();
  (trailing, inline)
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
