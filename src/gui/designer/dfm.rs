//! Delphi-style `.dfm` form-file parsing (pascal-rs dialect).
//!
//! [`super::codegen::generate_dfm`] emits a `.dfm`-like object block; this
//! module reads that dialect back into a [`FormModel`], completing the
//! two-way form-file story (designer ⇄ text, like Delphi's `.dfm` /
//! Lazarus's `.lfm`).
//!
//! Dialect (what `generate_dfm` emits, parsed tolerantly):
//! - `object <Name>: <Type>` opens the form (any type is accepted) or a control
//! - properties: `Prop = Value` with an optional trailing `;`; strings are
//!   single-quoted with `''` escapes; list props (`Items`) join lines with `|`
//! - events: `OnXxx = HandlerName` (bare identifier, value unquoted)
//! - `end` (optionally followed by `;` or `>`) closes each object
//! - blank lines and whole-line `{...}` comments are skipped
//!
//! Known limitations vs real Delphi `.dfm` (documented, not accidental):
//! no nested child controls (container children), no binary/hex values, no
//! `item ... end` collections, and unknown properties are ignored rather than
//! preserved. Property *values* the parser knows about round-trip exactly.

use super::model::{Control, ControlKind, FormModel, PropKind, PropValue, props_for};

/// A `.dfm` parse failure with its 1-based source line.
#[derive(Debug, Clone, PartialEq, thiserror::Error)]
#[error("line {line}: {message}")]
pub struct DfmError {
    pub line: usize,
    pub message: String,
}

fn err(line: usize, message: impl Into<String>) -> DfmError {
    DfmError {
        line,
        message: message.into(),
    }
}

/// Parse a `.dfm`-like form definition back into a [`FormModel`].
pub fn parse_dfm(text: &str) -> Result<FormModel, DfmError> {
    DfmParser {
        lines: text.lines().collect(),
        pos: 0,
    }
    .parse()
}

struct DfmParser<'a> {
    lines: Vec<&'a str>,
    pos: usize,
}

impl<'a> DfmParser<'a> {
    /// Advance past blank lines and whole-line comments; return the next
    /// content line with its 1-based line number (trimmed).
    fn next_content_line(&mut self) -> Option<(usize, &'a str)> {
        while self.pos < self.lines.len() {
            let raw = self.lines[self.pos];
            self.pos += 1;
            let trimmed = raw.trim();
            if trimmed.is_empty() || trimmed.starts_with('{') {
                continue;
            }
            return Some((self.pos, trimmed));
        }
        None
    }

    fn parse(mut self) -> Result<FormModel, DfmError> {
        let (line_no, line) = self
            .next_content_line()
            .ok_or_else(|| err(1, "empty form file: expected `object <Name>: TForm`"))?;
        let (form_name, _form_type) = parse_object_header(line, line_no)?;
        let mut form = FormModel::new(form_name);

        // depth: 1 = inside the form object, 2 = inside a control object
        let mut depth = 1usize;
        let mut current: Option<Control> = None;

        while let Some((ln, line)) = self.next_content_line() {
            if line.starts_with("object") {
                depth += 1;
                if depth >= 3 {
                    return Err(err(
                        ln,
                        "nested child controls are not supported in this dialect",
                    ));
                }
                let (name, type_name) = parse_object_header(line, ln)?;
                let kind = ControlKind::from_dfm_type(&type_name)
                    .ok_or_else(|| err(ln, format!("unknown control type: {type_name}")))?;
                current = Some(Control::new(name, kind, 0, 0));
            } else if is_end(line) {
                depth = depth.saturating_sub(1);
                if let Some(control) = current.take() {
                    form.controls.push(control);
                }
                if depth == 0 {
                    // Form closed: only blanks/comments may remain.
                    if let Some((ln, line)) = self.next_content_line() {
                        return Err(err(
                            ln,
                            format!("unexpected content after final `end`: {line}"),
                        ));
                    }
                    return Ok(form);
                }
            } else if let Some((prop, value)) = split_prop(line, ln)? {
                match current.as_mut() {
                    Some(control) => apply_control_prop(control, prop, value, ln)?,
                    None => apply_form_prop(&mut form, prop, value, ln)?,
                }
            } else {
                return Err(err(ln, format!("unrecognized line: {line}")));
            }
        }

        Err(err(
            self.lines.len(),
            "unexpected end of file: missing `end`",
        ))
    }
}

/// Parse `object <Name>: <Type>` (whitespace around `:` tolerated).
fn parse_object_header(line: &str, line_no: usize) -> Result<(String, String), DfmError> {
    let rest = line
        .strip_prefix("object")
        .ok_or_else(|| err(line_no, format!("expected `object`, found: {line}")))?;
    let rest = rest.trim();
    let (name, type_name) = rest.split_once(':').ok_or_else(|| {
        err(
            line_no,
            format!("expected `object <Name>: <Type>`, found: {line}"),
        )
    })?;
    let name = name.trim();
    let type_name = type_name.trim();
    if !is_ident(name) {
        return Err(err(line_no, format!("invalid component name: {name}")));
    }
    if !is_ident(type_name) {
        return Err(err(line_no, format!("invalid component type: {type_name}")));
    }
    Ok((name.to_string(), type_name.to_string()))
}

/// `end`, optionally followed by `;` or `>` (Delphi's streaming terminator).
fn is_end(line: &str) -> bool {
    line.trim_end_matches([';', '>']).trim() == "end"
}

/// Split `Name = Value` at the first `=`; strips one optional trailing `;`.
fn split_prop(line: &str, line_no: usize) -> Result<Option<(&str, &str)>, DfmError> {
    let Some((name, value)) = line.split_once('=') else {
        return Err(err(
            line_no,
            format!("expected `Prop = Value`, found: {line}"),
        ));
    };
    let name = name.trim();
    if !is_ident(name) {
        return Err(err(line_no, format!("invalid property name: {name}")));
    }
    let mut value = value.trim();
    if let Some(stripped) = value.strip_suffix(';') {
        value = stripped.trim_end();
    }
    Ok(Some((name, value)))
}

/// Pascal identifier: starts with a letter or `_`, continues alnum/`_`.
fn is_ident(s: &str) -> bool {
    let mut chars = s.chars();
    match chars.next() {
        Some(c) if c.is_alphabetic() || c == '_' => {}
        _ => return false,
    }
    chars.all(|c| c.is_alphanumeric() || c == '_')
}

/// Remove the outer single quotes of a `.dfm` string, unescaping `''` -> `'`.
fn unquote(value: &str, line_no: usize) -> Result<String, DfmError> {
    let bad = || err(line_no, format!("expected quoted string, found: {value}"));
    let mut chars = value.chars();
    if chars.next() != Some('\'') {
        return Err(bad());
    }
    let mut out = String::new();
    while let Some(c) = chars.next() {
        match c {
            '\'' => {
                if chars.next() == Some('\'') {
                    out.push('\'');
                } else {
                    // Closing quote: only trailing whitespace allowed.
                    let rest: String = chars.collect();
                    if !rest.trim().is_empty() {
                        return Err(bad());
                    }
                    return Ok(out);
                }
            }
            c => out.push(c),
        }
    }
    Err(bad())
}

/// Apply a property line to the form itself.
fn apply_form_prop(
    form: &mut FormModel,
    name: &str,
    value: &str,
    line_no: usize,
) -> Result<(), DfmError> {
    match name {
        "Width" | "Height" => {
            let n = parse_int(value, line_no)?;
            if name == "Width" {
                form.width = n;
            } else {
                form.height = n;
            }
        }
        // Left/Top and unknown form properties are tolerated and ignored.
        _ => {}
    }
    Ok(())
}

/// Apply a property line to the control currently being parsed.
fn apply_control_prop(
    control: &mut Control,
    name: &str,
    value: &str,
    line_no: usize,
) -> Result<(), DfmError> {
    // Events first: `OnXxx = HandlerName` (bare identifier, per generate_dfm).
    if name.starts_with("On") && is_ident(value) && !value.starts_with('\'') {
        control.events.insert(name.to_string(), value.to_string());
        return Ok(());
    }
    // Known property: parse per the spec's declared kind.
    if let Some(spec) = props_for(control.kind).into_iter().find(|s| s.name == name) {
        let parsed = match spec.kind {
            PropKind::Int => PropValue::Int(parse_int(value, line_no)?),
            PropKind::Bool => PropValue::Bool(parse_bool(value, line_no)?),
            PropKind::Color => PropValue::Color(unquote(value, line_no)?),
            PropKind::Text => {
                let s = unquote(value, line_no)?;
                let s = if name == "Items" {
                    // `|`-joined line list (see codegen::emit_prop).
                    s.split('|').collect::<Vec<_>>().join("\n")
                } else {
                    s
                };
                PropValue::Text(s)
            }
            PropKind::Enum(_) => PropValue::Text(unquote(value, line_no)?),
        };
        control.set_prop(name, parsed);
        return Ok(());
    }
    // Unknown property: tolerated and ignored (documented dialect limitation).
    Ok(())
}

fn parse_int(value: &str, line_no: usize) -> Result<i32, DfmError> {
    value
        .parse::<i32>()
        .map_err(|_| err(line_no, format!("expected integer, found: {value}")))
}

fn parse_bool(value: &str, line_no: usize) -> Result<bool, DfmError> {
    match value.to_ascii_lowercase().as_str() {
        "true" => Ok(true),
        "false" => Ok(false),
        _ => Err(err(
            line_no,
            format!("expected True or False, found: {value}"),
        )),
    }
}

#[cfg(test)]
mod tests {
    use super::super::codegen::generate_dfm;
    use super::*;

    fn sample_form() -> FormModel {
        let mut form = FormModel::new("Form1");
        form.width = 400;
        form.height = 300;
        let idx = form.add_control_at(ControlKind::Button, 24, 24);
        form.controls[idx].set_prop("Caption", PropValue::Text("OK".into()));
        form.controls[idx]
            .events
            .insert("OnClick".into(), "Button1Click".into());
        let idx = form.add_control_at(ControlKind::Edit, 24, 64);
        form.controls[idx].set_prop("Text", PropValue::Text("it''s".into()));
        let idx = form.add_control_at(ControlKind::ListBox, 24, 104);
        form.controls[idx].set_prop("Items", PropValue::Text("a\nb\nc".into()));
        form
    }

    #[test]
    fn roundtrips_codegen_output() {
        let form = sample_form();
        let dfm = generate_dfm(&form);
        let back = parse_dfm(&dfm).expect("generated .dfm must parse");
        assert_eq!(back, form);
    }

    #[test]
    fn parses_tolerant_hand_written_dfm() {
        // No semicolons, blank lines, comments, `end;`/`end>` terminators,
        // case-insensitive booleans, negative ints — all accepted.
        let dfm = "{ saved by hand }\nobject Form1: TForm\n\n  Left = 8\n  Top = -4\n  Width = 640\n  Height = 480\n\n  object Panel1: TPanel\n    Left = 10\n    Top = 20\n    Enabled = false\n    Visible = True\n  end\n\n  object Button1: TButton\n    Caption = 'Hello ''world''';\n    OnClick = Button1Click\n  end;\nend>\n";
        let form = parse_dfm(dfm).expect("tolerant .dfm must parse");
        assert_eq!(form.name, "Form1");
        assert_eq!(form.width, 640);
        assert_eq!(form.height, 480);
        assert_eq!(form.controls.len(), 2);
        let panel = &form.controls[0];
        assert_eq!(panel.kind, ControlKind::Panel);
        assert_eq!(panel.left(), 10);
        assert_eq!(panel.top(), 20);
        assert!(!panel.bool_prop("Enabled"));
        assert!(panel.bool_prop("Visible"));
        let button = &form.controls[1];
        assert_eq!(button.text_prop("Caption"), "Hello 'world'");
        assert_eq!(button.events.get("OnClick").unwrap(), "Button1Click");
    }

    #[test]
    fn items_pipe_join_roundtrips() {
        let mut form = FormModel::new("F");
        let idx = form.add_control_at(ControlKind::ListBox, 0, 0);
        form.controls[idx].set_prop("Items", PropValue::Text("a\nb".into()));
        let back = parse_dfm(&generate_dfm(&form)).unwrap();
        assert_eq!(back.controls[0].text_prop("Items"), "a\nb");
    }

    #[test]
    fn errors_carry_line_numbers() {
        // Unknown control type on line 2.
        let e = parse_dfm("object Form1: TForm\n  object X: TWidget\n  end\nend\n").unwrap_err();
        assert_eq!(e.line, 2);
        assert!(e.to_string().contains("line 2"), "{e}");

        // Missing final `end`.
        let e = parse_dfm("object Form1: TForm\n  Left = 1\n").unwrap_err();
        assert!(e.message.contains("missing `end`"), "{e}");

        // Unterminated string.
        let e = parse_dfm(
            "object Form1: TForm\n  object B1: TButton\n    Caption = 'oops\n  end\nend\n",
        )
        .unwrap_err();
        assert_eq!(e.line, 3);

        // Bad integer for a typed prop.
        let e = parse_dfm("object Form1: TForm\n  Width = wide\n").unwrap_err();
        assert_eq!(e.line, 2);

        // Nested container child (depth 3).
        let e = parse_dfm(
            "object Form1: TForm\n  object P1: TPanel\n    object L1: TLabel\n    end\n  end\nend\n",
        )
        .unwrap_err();
        assert!(e.message.contains("nested"), "{e}");
    }

    #[test]
    fn unknown_props_are_ignored() {
        let form = parse_dfm(
            "object Form1: TForm\n  TabOrder = 0\n  object B1: TButton\n    Tag = 5\n  end\nend\n",
        )
        .expect("unknown props must be tolerated");
        assert!(form.controls[0].props.keys().all(|k| k != "Tag"));
    }

    #[test]
    fn empty_input_is_an_error() {
        assert!(parse_dfm("").is_err());
        assert!(parse_dfm("   \n { comment only }\n").is_err());
    }
}
