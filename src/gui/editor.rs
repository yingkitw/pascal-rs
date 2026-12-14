//! Source file model, project scanning, and Pascal syntax highlighting for
//! the code editor. Highlighting reuses the real [`pascal::Lexer`] so colors
//! always match what the compiler accepts.

use crate::gui::designer::FormModel;
use pascal::Token;
use pascal::lexer::Lexer;
use std::path::{Path, PathBuf};

/// An open `.pas` file plus its optional visual form definition.
pub struct SourceFile {
    pub path: PathBuf,
    pub text: String,
    pub dirty: bool,
    /// Visual form bound to this file (`None` until designed or loaded).
    pub form: Option<FormModel>,
    pub form_dirty: bool,
}

impl SourceFile {
    pub fn new_untitled() -> SourceFile {
        SourceFile {
            path: PathBuf::from("untitled.pas"),
            text: String::new(),
            dirty: true,
            form: None,
            form_dirty: false,
        }
    }

    pub fn load(path: &Path) -> std::io::Result<SourceFile> {
        let text = std::fs::read_to_string(path)?;
        let form = FormModel::load(path);
        Ok(SourceFile {
            path: path.to_path_buf(),
            text,
            dirty: false,
            form_dirty: false,
            form,
        })
    }

    pub fn name(&self) -> String {
        self.path
            .file_name()
            .map(|n| n.to_string_lossy().into_owned())
            .unwrap_or_else(|| "untitled".into())
    }

    /// Write the source text and the sidecar form file (if any).
    pub fn save(&mut self) -> std::io::Result<()> {
        if self.dirty || self.path == PathBuf::from("untitled.pas") {
            std::fs::write(&self.path, &self.text)?;
            self.dirty = false;
        }
        if let Some(form) = &self.form {
            if self.form_dirty {
                form.save(&self.path)?;
                self.form_dirty = false;
            }
        }
        Ok(())
    }
}

/// Recursively collect `.pas` files under `root`, skipping hidden dirs and
/// build output directories.
pub fn scan_pascal_files(root: &Path) -> Vec<PathBuf> {
    let mut out = Vec::new();
    scan_dir(root, &mut out, 0);
    out.sort();
    out
}

fn scan_dir(dir: &Path, out: &mut Vec<PathBuf>, depth: usize) {
    if depth > 8 {
        return;
    }
    let Ok(entries) = std::fs::read_dir(dir) else {
        return;
    };
    for entry in entries.flatten() {
        let path = entry.path();
        let name = entry.file_name().to_string_lossy().into_owned();
        if path.is_dir() {
            if name.starts_with('.') || matches!(name.as_str(), "target" | "build" | "node_modules")
            {
                continue;
            }
            scan_dir(&path, out, depth + 1);
        } else if name.ends_with(".pas") {
            out.push(path);
        }
    }
}

// ---------------------------------------------------------------------------
// Syntax highlighting
// ---------------------------------------------------------------------------

fn is_keyword(token: &Token) -> bool {
    use Token::*;
    matches!(
        token,
        Program
            | Var
            | Const
            | Type
            | Begin
            | End
            | If
            | Then
            | Else
            | While
            | Do
            | For
            | To
            | DownTo
            | Repeat
            | Until
            | Case
            | Of
            | When
            | With
            | Procedure
            | Function
            | Forward
            | External
            | Inline
            | Assembler
            | Uses
            | Unit
            | Interface
            | Implementation
            | Initialization
            | Finalization
            | Class
            | Object
            | Inherited
            | Virtual
            | Override
            | Abstract
            | Sealed
            | Private
            | Protected
            | Public
            | Published
            | Property
            | Read
            | Write
            | Constructor
            | Destructor
            | Operator
            | Try
            | Except
            | Finally
            | Raise
            | Exit
            | Break
            | Continue
            | Goto
            | Label
            | Array
            | Record
            | Set
            | File
            | Packed
            | String
            | Integer
            | Real
            | Boolean
            | Char
            | Pointer
            | Nil
            | True
            | False
            | And
            | Or
            | Not
            | Xor
            | Shl
            | Shr
            | Mod
            | In
            | Is
            | As
            | Divide
    )
}

fn is_literal(token: &Token) -> bool {
    matches!(
        token,
        Token::IntegerLiteral(_)
            | Token::RealLiteral(_)
            | Token::StringLiteral(_)
            | Token::PascalStringLiteral(_)
            | Token::CharLiteral(_)
    )
}

fn token_color(token: &Token, visuals: &egui::Visuals) -> egui::Color32 {
    if is_keyword(token) {
        // Keyword blue that reads on both light and dark themes.
        egui::Color32::from_rgb(86, 156, 214)
    } else if is_literal(token) {
        egui::Color32::from_rgb(206, 145, 120)
    } else if matches!(token, Token::LineComment | Token::BlockComment) {
        visuals.weak_text_color()
    } else {
        visuals.text_color()
    }
}

/// egui text layouter that colorizes Pascal source using the project lexer.
pub fn pascal_layouter(
    ui: &egui::Ui,
    text: &dyn egui::TextBuffer,
    _wrap: f32,
) -> std::sync::Arc<egui::Galley> {
    let source = text.as_str();
    let visuals = ui.visuals().clone();
    let mut job = egui::text::LayoutJob::default();
    let font = egui::TextStyle::Monospace.resolve(ui.style());

    let mut lexer = Lexer::new(source);
    let mut pos = 0usize;
    while let Some(result) = lexer.next_token() {
        let Ok((start, token, end)) = result else {
            break;
        };
        if start > pos {
            job.append(
                &source[pos..start],
                0.0,
                egui::TextFormat::simple(font.clone(), visuals.text_color()),
            );
        }
        job.append(
            &source[start..end],
            0.0,
            egui::TextFormat::simple(font.clone(), token_color(&token, &visuals)),
        );
        pos = end;
    }
    if pos < source.len() {
        job.append(
            &source[pos..],
            0.0,
            egui::TextFormat::simple(font, visuals.text_color()),
        );
    }
    ui.painter().layout_job(job)
}

/// Convert a char index into (line, column), 1-based — for the status bar.
pub fn char_index_to_line_col(text: &str, char_index: usize) -> (usize, usize) {
    let mut line = 1usize;
    let mut col = 1usize;
    for (i, c) in text.chars().enumerate() {
        if i >= char_index {
            break;
        }
        if c == '\n' {
            line += 1;
            col = 1;
        } else {
            col += 1;
        }
    }
    (line, col)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn scan_finds_pascal_files() {
        let dir = std::env::temp_dir().join(format!("pascal_gui_scan_{}", std::process::id()));
        std::fs::create_dir_all(dir.join("sub")).unwrap();
        std::fs::write(dir.join("a.pas"), "program A;").unwrap();
        std::fs::write(dir.join("sub/b.pas"), "program B;").unwrap();
        std::fs::write(dir.join("sub/c.txt"), "nope").unwrap();
        let files = scan_pascal_files(&dir);
        assert_eq!(files.len(), 2);
        assert!(files.iter().all(|f| f.extension().unwrap() == "pas"));
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn line_col_counts() {
        assert_eq!(char_index_to_line_col("ab\ncd", 0), (1, 1));
        assert_eq!(char_index_to_line_col("ab\ncd", 3), (2, 2));
        assert_eq!(char_index_to_line_col("ab\ncd", 5), (2, 4));
    }

    #[test]
    fn keyword_classification() {
        assert!(is_keyword(&Token::Program));
        assert!(is_keyword(&Token::Begin));
        assert!(!is_keyword(&Token::Identifier("x".into())));
        assert!(is_literal(&Token::IntegerLiteral(42)));
        assert!(is_literal(&Token::StringLiteral("s".into())));
        assert!(!is_literal(&Token::Identifier("x".into())));
    }
}
