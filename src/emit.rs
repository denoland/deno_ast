// Copyright 2018-2024 the Deno authors. All rights reserved. MIT license.

use base64::Engine;
use oxc::ast::ast::Program;
use oxc::codegen::{
  Codegen, CodegenOptions, CodegenReturn, CommentOptions, IndentChar,
  LegalComment,
};
use thiserror::Error;

use crate::ModuleSpecifier;

#[derive(Default, Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SourceMapOption {
  /// Source map should be inlined into the source (default)
  #[default]
  Inline,
  /// Source map should be generated as a separate file.
  Separate,
  /// Source map should not be generated at all.
  None,
}

#[derive(Debug, Clone, Hash)]
pub struct EmitOptions {
  /// How and if source maps should be generated.
  pub source_map: SourceMapOption,
  /// Base url to use for source maps.
  pub source_map_base: Option<ModuleSpecifier>,
  /// The `"file"` field of the generated source map.
  pub source_map_file: Option<String>,
  /// Whether to inline the source contents in the source map. Defaults to `true`.
  pub inline_sources: bool,
  /// Whether to remove comments in the output. Defaults to `false`.
  pub remove_comments: bool,
  /// Whether to escape non-ASCII characters in the output as `\uXXXX`.
  /// Defaults to `false`.
  pub ascii_only: bool,
}

impl Default for EmitOptions {
  fn default() -> Self {
    EmitOptions {
      source_map: SourceMapOption::default(),
      source_map_base: None,
      source_map_file: None,
      inline_sources: true,
      remove_comments: false,
      ascii_only: false,
    }
  }
}

/// Source emitted based on the emit options.
#[derive(PartialEq, Eq, PartialOrd, Ord, Hash, Clone, Debug)]
pub struct EmittedSourceText {
  /// Emitted text as utf8 bytes.
  pub text: String,
  /// Source map back to the original file.
  pub source_map: Option<String>,
}

#[derive(Debug, Error, deno_error::JsError)]
pub enum EmitError {
  #[class(type)]
  #[error("Source map error: {0}")]
  SourceMap(String),
  #[class(type)]
  #[error(transparent)]
  SourceMapEncode(#[from] base64::EncodeSliceError),
}

/// Emits the program as a string of JavaScript code with optional source map.
pub fn emit(
  program: &Program<'_>,
  source_text: &str,
  file_name: &str,
  emit_options: &EmitOptions,
) -> Result<EmittedSourceText, EmitError> {
  emit_with_trailing_comments(
    program,
    source_text,
    file_name,
    emit_options,
    &[],
    &[],
  )
}

/// A trailing comment to print at the end of the generated line with the
/// last code from its source line.
#[derive(Debug)]
pub(crate) struct TrailingComment<'a> {
  /// 0-based source line, as in source maps.
  pub source_line: u32,
  pub text: &'a str,
}

/// A comment inside a line, which oxc's codegen doesn't print (ex. a
/// comment before a call argument or array element, or `a /*: T */`). It is
/// inserted next to the code it's attached to, using the source map.
#[derive(Debug)]
pub(crate) struct InlineComment<'a> {
  /// Start of the comment in the source.
  pub start: u32,
  pub text: &'a str,
  /// For a leading comment, the start of the code it precedes. Otherwise,
  /// the comment follows code on its line.
  pub leading_anchor: Option<u32>,
}

/// Like [`emit`], also printing comments oxc's codegen doesn't print (see
/// `TrailingComment` and `InlineComment`).
pub(crate) fn emit_with_trailing_comments(
  program: &Program<'_>,
  source_text: &str,
  file_name: &str,
  emit_options: &EmitOptions,
  trailing_comments: &[TrailingComment<'_>],
  inline_comments: &[InlineComment<'_>],
) -> Result<EmittedSourceText, EmitError> {
  let wants_source_map = emit_options.source_map != SourceMapOption::None;
  let (trailing_comments, inline_comments) = if emit_options.remove_comments {
    (&[] as &[_], &[] as &[_])
  } else {
    (trailing_comments, inline_comments)
  };
  // the source map is needed to place the comments
  let need_source_map = wants_source_map
    || !trailing_comments.is_empty()
    || !inline_comments.is_empty();

  let codegen_options = CodegenOptions {
    source_map_path: if need_source_map {
      Some(std::path::PathBuf::from(file_name))
    } else {
      None
    },
    indent_char: IndentChar::Space,
    indent_width: 2,
    ascii_only: emit_options.ascii_only,
    comments: if emit_options.remove_comments {
      CommentOptions {
        normal: false,
        jsdoc: false,
        annotation: false,
        legal: LegalComment::None,
      }
    } else {
      CommentOptions::default()
    },
    ..Default::default()
  };

  let codegen_ret: CodegenReturn = Codegen::new()
    .with_options(codegen_options)
    .with_source_text(source_text)
    .build(program);

  let (code, source_map) = match codegen_ret.map {
    Some(source_map)
      if !trailing_comments.is_empty() || !inline_comments.is_empty() =>
    {
      let (code, source_map) = reinsert_comments(
        codegen_ret.code,
        source_map,
        source_text,
        trailing_comments,
        inline_comments,
      );
      (code, Some(source_map))
    }
    map => (codegen_ret.code, map),
  };
  let mut src_buf = code.into_bytes();
  let mut map: Option<Vec<u8>> = None;

  if wants_source_map && let Some(mut source_map) = source_map {
    // Apply source_map_base: make source urls relative to the base url
    if let Some(base) = &emit_options.source_map_base {
      debug_assert!(
        base.as_str().ends_with('/'),
        "source map base should end with a slash"
      );
      let new_sources: Vec<Option<String>> = source_map
        .get_sources()
        .map(|source| {
          source.map(|source| {
            ModuleSpecifier::parse(source)
              .ok()
              .and_then(|specifier| base.make_relative(&specifier))
              .filter(|relative| !relative.is_empty())
              .unwrap_or_else(|| source.to_string())
          })
        })
        .collect();
      source_map.set_sources(new_sources);
    }

    // Apply source_map_file
    if let Some(ref file) = emit_options.source_map_file {
      source_map.set_file(file.as_str());
    }

    // Inline source contents if requested. Codegen includes them, so remove
    // them otherwise.
    if emit_options.inline_sources {
      source_map.set_source_contents(vec![Some(source_text)]);
    } else {
      let source_count = source_map.get_sources().count();
      source_map.set_source_contents(vec![None; source_count]);
    }

    let map_buf = source_map.to_json_string().into_bytes();

    if emit_options.source_map == SourceMapOption::Inline {
      let mut inline_buf = vec![0; map_buf.len() * 4 / 3 + 4];
      let size = base64::prelude::BASE64_STANDARD
        .encode_slice(&map_buf, &mut inline_buf)
        .map_err(EmitError::SourceMapEncode)?;
      let inline_buf = &inline_buf[..size];
      let prelude_text = "//# sourceMappingURL=data:application/json;base64,";
      let src_has_trailing_newline = src_buf.ends_with(b"\n");
      let additional_capacity = if src_has_trailing_newline { 0 } else { 1 }
        + prelude_text.len()
        + inline_buf.len();
      src_buf.reserve(additional_capacity);
      if !src_has_trailing_newline {
        src_buf.push(b'\n');
      }
      src_buf.extend(prelude_text.as_bytes());
      src_buf.extend(inline_buf);
    } else {
      map = Some(map_buf);
    }
  }

  Ok(EmittedSourceText {
    text: unsafe { String::from_utf8_unchecked(src_buf) },
    source_map: map.map(|b| unsafe { String::from_utf8_unchecked(b) }),
  })
}

/// Inserts the comments codegen didn't print into the generated code and
/// updates the source map for the moved code.
///
/// Each trailing comment is appended to the end of the generated line holding
/// the last mapped code from its source line. Each inline comment is inserted
/// next to the mapped code it's attached to, only where that can't change the
/// code's meaning: a block comment without line breaks between two tokens,
/// and other comments, followed by a line break, at the start of a line or
/// after punctuation a line break can follow (see `can_break_line_after`).
fn reinsert_comments(
  code: String,
  source_map: oxc_sourcemap::SourceMap<'_>,
  source_text: &str,
  trailing_comments: &[TrailingComment<'_>],
  inline_comments: &[InlineComment<'_>],
) -> (String, oxc_sourcemap::SourceMap<'static>) {
  let code_line_starts = line_starts(&code);
  let mut insertions = Vec::new();
  // inline comments first, so a comment after the last code of a line goes
  // before the line's trailing comments
  if !inline_comments.is_empty() {
    InlineCommentPlacer::new(
      &code,
      &code_line_starts,
      &source_map,
      source_text,
    )
    .insertions(inline_comments, &mut insertions);
  }
  trailing_comment_insertions(
    &code,
    &code_line_starts,
    &source_map,
    trailing_comments,
    &mut insertions,
  );
  if insertions.is_empty() {
    return (code, source_map.into_owned());
  }
  // stable, so comments at the same position keep their order
  insertions.sort_by_key(|insertion| insertion.offset);

  let mut output = String::with_capacity(
    code.len() + insertions.iter().map(|i| i.text.len()).sum::<usize>(),
  );
  let mut last = 0;
  for insertion in &insertions {
    output.push_str(&code[last..insertion.offset]);
    output.push_str(&insertion.text);
    last = insertion.offset;
  }
  output.push_str(&code[last..]);

  // Move the mappings after each insertion. Text inserted at a mapped
  // position comes before the mapped code.
  let mut shifts = Vec::with_capacity(insertions.len());
  let mut total = 0;
  for insertion in &insertions {
    total += insertion.text.len();
    shifts.push((insertion.offset, total));
  }
  let old_columns = Utf16Columns::new(&code, &code_line_starts);
  let output_line_starts = line_starts(&output);
  let new_columns = Utf16Columns::new(&output, &output_line_starts);
  let mut parts = source_map.into_owned().into_parts();
  parts.tokens = parts
    .tokens
    .iter()
    .map(|token| {
      let offset = old_columns
        .offset(token.get_dst_line(), token.get_dst_col())
        .unwrap_or(code.len());
      let index = shifts.partition_point(|(at, _)| *at <= offset);
      let shift = if index == 0 { 0 } else { shifts[index - 1].1 };
      let (dst_line, dst_col) = new_columns.position(offset + shift);
      oxc_sourcemap::Token::new(
        dst_line,
        dst_col,
        token.get_src_line(),
        token.get_src_col(),
        token.get_source_id(),
        token.get_name_id(),
      )
    })
    .collect();
  parts.token_chunks = None;
  (output, oxc_sourcemap::SourceMap::from_parts(parts))
}

/// Text to insert at a byte offset of the generated code.
struct Insertion {
  offset: usize,
  text: String,
}

fn trailing_comment_insertions(
  code: &str,
  line_starts: &[usize],
  source_map: &oxc_sourcemap::SourceMap<'_>,
  trailing_comments: &[TrailingComment<'_>],
  insertions: &mut Vec<Insertion>,
) {
  use std::collections::HashMap;

  if trailing_comments.is_empty() {
    return;
  }
  // The last generated line for each source line. Nodes created by transforms
  // map to the start of the file, so ignore those mappings when the first line
  // has others.
  let mut last_generated_line = HashMap::<u32, u32>::new();
  let mut first_line_start_generated_line = None::<u32>;
  for token in source_map.get_tokens() {
    if token.get_source_id() != Some(0) {
      continue;
    }
    let (src_line, dst_line) = (token.get_src_line(), token.get_dst_line());
    if src_line == 0 && token.get_src_col() == 0 {
      let line = first_line_start_generated_line.get_or_insert(dst_line);
      *line = (*line).min(dst_line);
      continue;
    }
    let line = last_generated_line.entry(src_line).or_insert(dst_line);
    *line = (*line).max(dst_line);
  }
  if let Some(line) = first_line_start_generated_line {
    last_generated_line.entry(0).or_insert(line);
  }

  let mut appended = HashMap::<u32, String>::new();
  for comment in trailing_comments {
    let Some(&line) = last_generated_line.get(&comment.source_line) else {
      // the code was removed
      continue;
    };
    let line_text = generated_line(code, line_starts, line as usize);
    // A template or block comment may continue on the next line, which
    // would contain the comment.
    if line_text.contains('`')
      || line_text.rfind("/*").is_some_and(|open| {
        line_text.rfind("*/").is_none_or(|close| close < open)
      })
    {
      continue;
    }
    let text = appended.entry(line).or_default();
    text.push(' ');
    text.push_str(comment.text);
  }
  for (line, text) in appended {
    let line = line as usize;
    let offset =
      line_starts[line] + generated_line(code, line_starts, line).len();
    insertions.push(Insertion { offset, text });
  }
}

/// Places inline comments using the source map.
struct InlineCommentPlacer<'a> {
  code: &'a str,
  source_text: &'a str,
  /// Generated offsets for each mapped source offset.
  generated_by_source: std::collections::HashMap<usize, Vec<usize>>,
  /// Sorted mapped source offsets.
  mapped_source_offsets: Vec<usize>,
  /// Sorted mapped generated offsets.
  mapped_generated_offsets: Vec<usize>,
}

impl<'a> InlineCommentPlacer<'a> {
  fn new(
    code: &'a str,
    code_line_starts: &'a [usize],
    source_map: &oxc_sourcemap::SourceMap<'_>,
    source_text: &'a str,
  ) -> Self {
    let source_line_starts = line_starts(source_text);
    let source_columns = Utf16Columns::new(source_text, &source_line_starts);
    let code_columns = Utf16Columns::new(code, code_line_starts);
    let mut generated_by_source =
      std::collections::HashMap::<usize, Vec<usize>>::new();
    let mut mapped_generated_offsets = Vec::new();
    for token in source_map.get_tokens() {
      let Some(generated) =
        code_columns.offset(token.get_dst_line(), token.get_dst_col())
      else {
        continue;
      };
      mapped_generated_offsets.push(generated);
      if token.get_source_id() != Some(0) {
        continue;
      }
      let Some(source) =
        source_columns.offset(token.get_src_line(), token.get_src_col())
      else {
        continue;
      };
      let generated_offsets = generated_by_source.entry(source).or_default();
      if !generated_offsets.contains(&generated) {
        generated_offsets.push(generated);
      }
    }
    mapped_generated_offsets.sort_unstable();
    mapped_generated_offsets.dedup();
    let mut mapped_source_offsets =
      generated_by_source.keys().copied().collect::<Vec<_>>();
    mapped_source_offsets.sort_unstable();
    Self {
      code,
      source_text,
      generated_by_source,
      mapped_source_offsets,
      mapped_generated_offsets,
    }
  }

  /// The only generated offset of the code at a source offset.
  fn generated_offset(&self, source_offset: usize) -> Option<usize> {
    match self.generated_by_source.get(&source_offset)?.as_slice() {
      [offset] => Some(*offset),
      // ex. code that a transform duplicated
      _ => None,
    }
  }

  /// The generated offset of the code a leading comment is attached to.
  /// Codegen may remove its parentheses, mapping the code inside them.
  fn anchor_generated_offset(&self, mut anchor: usize) -> Option<usize> {
    loop {
      if let Some(offset) = self.generated_offset(anchor) {
        return Some(offset);
      }
      let rest = self.source_text[anchor..].strip_prefix('(')?;
      anchor = self.source_text.len() - rest.trim_start().len();
    }
  }

  fn previous_mapped_generated_offset(&self, offset: usize) -> usize {
    let index = self
      .mapped_generated_offsets
      .partition_point(|o| *o < offset);
    if index == 0 {
      0
    } else {
      self.mapped_generated_offsets[index - 1]
    }
  }

  fn next_mapped_generated_offset(&self, offset: usize) -> usize {
    let index = self
      .mapped_generated_offsets
      .partition_point(|o| *o <= offset);
    self
      .mapped_generated_offsets
      .get(index)
      .copied()
      .unwrap_or(self.code.len())
  }

  fn insertions(
    &self,
    comments: &[InlineComment<'_>],
    insertions: &mut Vec<Insertion>,
  ) {
    for comment in comments {
      let insertion = match comment.leading_anchor {
        // oxc attaches a comment before a token without a mapping (ex.
        // `a /*: T */)`) to that token
        Some(anchor) => {
          let anchor = anchor as usize;
          if let Some(offset) = self.member_access_offset(anchor) {
            // a line break can always precede `.` or `?.`
            self.leading_insertion(comment, offset, true)
          } else {
            match self.anchor_generated_offset(anchor) {
              Some(offset) => self
                .is_same_token(anchor, offset)
                .then(|| self.leading_insertion(comment, offset, false))
                .flatten(),
              None => self.trailing_insertion(comment),
            }
          }
        }
        None => self.trailing_insertion(comment),
      };
      insertions.extend(insertion);
    }
  }

  /// For a comment before the `.` or `?.` of a member access (ex. in a method
  /// chain), which has no mapping, the generated offset of the `.` or `?.`,
  /// found with the mapping of the property after it.
  fn member_access_offset(&self, anchor: usize) -> Option<usize> {
    let source = &self.source_text[anchor..];
    let dot = if source.starts_with("?.") {
      "?."
    } else if source.starts_with('.')
      && !source[1..].starts_with(|c: char| c.is_ascii_digit())
    {
      "."
    } else {
      return None;
    };
    let after_dot = &source[dot.len()..];
    let property_start =
      anchor + dot.len() + (after_dot.len() - after_dot.trim_start().len());
    let offset = self.generated_offset(property_start)?;
    (self.is_same_token(property_start, offset)
      && self.code[..offset].ends_with(dot))
    .then(|| offset - dot.len())
  }

  /// Whether the generated code at `offset` starts like the source code at
  /// `source_offset`. A transform can map other code to the source position
  /// (ex. a class field initializer moved to the constructor).
  fn is_same_token(&self, source_offset: usize, offset: usize) -> bool {
    let kind = |c: Option<char>| match c {
      // codegen may change the quotes or number format
      Some('"' | '\'' | '`') => Some('"'),
      Some(c) if c.is_ascii_digit() || c == '.' => Some('0'),
      c => c,
    };
    // codegen may add or remove parentheses (ex. around a type assertion)
    let first = |mut text: &str| {
      while let Some(rest) = text.strip_prefix('(') {
        text = rest.trim_start();
      }
      kind(text.chars().next())
    };
    let source = first(&self.source_text[source_offset..]);
    source.is_some() && source == first(&self.code[offset..])
  }

  /// Inserts a comment before the code it's attached to, which is at
  /// `offset` in the generated code.
  fn leading_insertion(
    &self,
    comment: &InlineComment<'_>,
    offset: usize,
    can_break_line: bool,
  ) -> Option<Insertion> {
    // codegen printed it
    let previous = self.previous_mapped_generated_offset(offset);
    if self.code[previous..offset].contains(comment.text) {
      return None;
    }
    let before = &self.code[..offset];
    let line_start = before
      .rfind(is_line_terminator)
      .map_or(0, |i| i + before[i..].chars().next().unwrap().len_utf8());
    let line_prefix = &before[line_start..];
    let indent = &line_prefix
      [..line_prefix.len() - line_prefix.trim_start_matches([' ', '\t']).len()];
    let at_line_start = line_prefix.trim().is_empty();
    let needs_line_break = comment.text.starts_with("//")
      || comment.text.contains(is_line_terminator);
    let text = if needs_line_break {
      if !at_line_start && !can_break_line && !can_break_line_after(before) {
        return None;
      }
      if at_line_start {
        format!("{}\n{indent}", comment.text)
      } else {
        format!("\n{indent}  {}\n{indent}  ", comment.text)
      }
    } else {
      let separator = if before
        .ends_with(|c: char| c.is_whitespace() || matches!(c, '(' | '[' | '{'))
      {
        ""
      } else {
        " "
      };
      format!("{separator}{} ", comment.text)
    };
    Some(Insertion { offset, text })
  }

  /// Inserts a block comment after the code it follows on its line, when that
  /// code was emitted as written (ex. `a /*: string */`).
  fn trailing_insertion(
    &self,
    comment: &InlineComment<'_>,
  ) -> Option<Insertion> {
    if !comment.text.starts_with("/*")
      || comment.text.contains(is_line_terminator)
    {
      return None;
    }
    let start = comment.start as usize;
    let index = self.mapped_source_offsets.partition_point(|o| *o < start);
    let source_offset =
      *self.mapped_source_offsets.get(index.checked_sub(1)?)?;
    let between = &self.source_text[source_offset..start];
    let code_before = between.trim_end();
    if code_before.is_empty()
      || between.contains(is_line_terminator)
      || code_before.contains("/*")
      || code_before.contains("//")
    {
      return None;
    }
    let generated = self.generated_offset(source_offset)?;
    if !self.code[generated..].starts_with(code_before) {
      return None;
    }
    let offset = generated + code_before.len();
    // the next generated character could continue the code's last token
    let is_word = |c: char| c.is_alphanumeric() || c == '_' || c == '$';
    if code_before.ends_with(is_word)
      && self.code[offset..].starts_with(is_word)
    {
      return None;
    }
    let next = self.next_mapped_generated_offset(offset);
    if self.code[offset..next.max(offset)].contains(comment.text) {
      return None;
    }
    let separator = if between.len() > code_before.len() {
      " "
    } else {
      ""
    };
    Some(Insertion {
      offset,
      text: format!("{separator}{}", comment.text),
    })
  }
}

/// Whether a line break can be added after the code without changing its
/// meaning: after punctuation that can't end a statement or an expression,
/// so it can't cause a semicolon to be inserted (ex. after `return` or
/// `a++`) or be in a restricted production (ex. before `=>`).
fn can_break_line_after(code: &str) -> bool {
  let code = code.trim_end();
  // the end of a postfix `++` or `--`
  if code.ends_with("++") || code.ends_with("--") {
    return false;
  }
  code.ends_with(|c: char| {
    matches!(
      c,
      '('
        | '['
        | '{'
        | ','
        | ';'
        | '='
        | '+'
        | '-'
        | '*'
        | '%'
        | '&'
        | '|'
        | '^'
        | '!'
        | '~'
        | '<'
        | '>'
        | '?'
        | ':'
    )
  })
}

/// Converts between byte offsets and source map positions, which count
/// columns in UTF-16 code units.
struct Utf16Columns<'a> {
  text: &'a str,
  line_starts: &'a [usize],
  /// For each line with non-ASCII text, the UTF-16 column and byte offset in
  /// the line of each character, built when first needed.
  tables: std::cell::RefCell<std::collections::HashMap<usize, Vec<(u32, u32)>>>,
}

impl<'a> Utf16Columns<'a> {
  fn new(text: &'a str, line_starts: &'a [usize]) -> Self {
    Self {
      text,
      line_starts,
      tables: Default::default(),
    }
  }

  fn line_text(&self, line: usize) -> &'a str {
    generated_line(self.text, self.line_starts, line)
  }

  /// Runs `f` with the line's column table, or `None` for an ASCII line.
  fn with_table<R>(
    &self,
    line: usize,
    f: impl FnOnce(Option<&[(u32, u32)]>) -> R,
  ) -> R {
    let line_text = self.line_text(line);
    if line_text.is_ascii() {
      return f(None);
    }
    let mut tables = self.tables.borrow_mut();
    let table = tables.entry(line).or_insert_with(|| {
      let mut units = 0;
      let mut table = line_text
        .char_indices()
        .map(|(index, c)| {
          let entry = (units, index as u32);
          units += c.len_utf16() as u32;
          entry
        })
        .collect::<Vec<_>>();
      table.push((units, line_text.len() as u32));
      table
    });
    f(Some(table))
  }

  fn offset(&self, line: u32, column: u32) -> Option<usize> {
    let line = line as usize;
    let start = *self.line_starts.get(line)?;
    let len = self.line_text(line).len();
    self.with_table(line, |table| match table {
      None => (column as usize <= len).then_some(start + column as usize),
      Some(table) => table
        .binary_search_by_key(&column, |(units, _)| *units)
        .ok()
        .map(|index| start + table[index].1 as usize),
    })
  }

  fn position(&self, offset: usize) -> (u32, u32) {
    let line = self.line_starts.partition_point(|s| *s <= offset) - 1;
    let in_line = (offset - self.line_starts[line]) as u32;
    let column = self.with_table(line, |table| match table {
      None => in_line,
      Some(table) => {
        let index = table.partition_point(|(_, byte)| *byte <= in_line) - 1;
        table[index].0
      }
    });
    (line as u32, column)
  }
}

/// The text of a generated line, without its line terminator.
fn generated_line<'a>(
  code: &'a str,
  line_starts: &[usize],
  index: usize,
) -> &'a str {
  let start = line_starts[index];
  let end = line_starts.get(index + 1).copied().unwrap_or(code.len());
  code[start..end].trim_end_matches(is_line_terminator)
}

pub(crate) fn is_line_terminator(c: char) -> bool {
  matches!(c, '\n' | '\r' | '\u{2028}' | '\u{2029}')
}

/// Byte offsets of the start of each line, splitting lines like source maps.
pub(crate) fn line_starts(text: &str) -> Vec<usize> {
  let mut starts = vec![0];
  let mut chars = text.char_indices().peekable();
  while let Some((i, c)) = chars.next() {
    if is_line_terminator(c) {
      if c == '\r' && chars.peek().is_some_and(|(_, next)| *next == '\n') {
        chars.next();
        starts.push(i + 2);
      } else {
        starts.push(i + c.len_utf8());
      }
    }
  }
  starts
}
