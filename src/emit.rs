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

/// Like [`emit`], also printing comments oxc's codegen doesn't print after
/// the code they trail (see `TrailingComment`).
pub(crate) fn emit_with_trailing_comments(
  program: &Program<'_>,
  source_text: &str,
  file_name: &str,
  emit_options: &EmitOptions,
  trailing_comments: &[TrailingComment<'_>],
) -> Result<EmittedSourceText, EmitError> {
  let wants_source_map = emit_options.source_map != SourceMapOption::None;
  let trailing_comments = if emit_options.remove_comments {
    &[]
  } else {
    trailing_comments
  };
  // the source map is needed to place trailing comments
  let need_source_map = wants_source_map || !trailing_comments.is_empty();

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

  let code = match &codegen_ret.map {
    Some(source_map) if !trailing_comments.is_empty() => {
      append_trailing_comments(codegen_ret.code, source_map, trailing_comments)
    }
    _ => codegen_ret.code,
  };
  let mut src_buf = code.into_bytes();
  let mut map: Option<Vec<u8>> = None;

  if wants_source_map && let Some(mut source_map) = codegen_ret.map {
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

/// Appends each trailing comment to the end of the generated line holding
/// the last mapped code from its source line. Text is only added at the ends
/// of lines, so the source map stays correct.
fn append_trailing_comments(
  code: String,
  source_map: &oxc_sourcemap::SourceMap,
  trailing_comments: &[TrailingComment<'_>],
) -> String {
  use std::collections::HashMap;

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

  let line_starts = line_starts(&code);
  let mut appended = HashMap::<u32, String>::new();
  for comment in trailing_comments {
    let Some(&line) = last_generated_line.get(&comment.source_line) else {
      // the code was removed
      continue;
    };
    let line_text = generated_line(&code, &line_starts, line as usize);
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
  if appended.is_empty() {
    return code;
  }

  let mut output = String::with_capacity(
    code.len() + appended.values().map(String::len).sum::<usize>(),
  );
  for (index, &start) in line_starts.iter().enumerate() {
    let line_text = generated_line(&code, &line_starts, index);
    let end = start + line_text.len();
    let next_start = line_starts.get(index + 1).copied().unwrap_or(code.len());
    output.push_str(line_text);
    if let Some(text) = appended.get(&(index as u32)) {
      output.push_str(text);
    }
    output.push_str(&code[end..next_start]);
  }
  output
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
