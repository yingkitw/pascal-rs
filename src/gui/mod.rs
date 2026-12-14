//! `pascal gui` — a Delphi-style IDE built on egui/eframe.
//!
//! Layout mirrors the classic RAD IDE: menu + toolbar on top, project file
//! tree on the left, Object Inspector on the right in design view, Messages
//! output at the bottom, and a tabbed code editor / form designer in the
//! center. Run/Compile shell out to the `pascal` binary so behavior matches
//! the CLI exactly.

mod designer;
mod editor;
mod runner;

use designer::{ControlKind, FormModel, PreviewState};
use editor::SourceFile;
use std::path::PathBuf;

/// Which central view is active (Delphi's F12 toggle).
#[derive(Clone, Copy, PartialEq, Eq)]
enum View {
    Code,
    Design,
}

pub struct GuiApp {
    files: Vec<SourceFile>,
    active: usize,
    root: PathBuf,
    project_files: Vec<PathBuf>,
    view: View,
    messages: Vec<String>,
    runner: Option<runner::Runner>,
    // Designer state
    sel: Option<usize>,
    placing: Option<ControlKind>,
    name_buf: String,
    preview_open: bool,
    preview_state: PreviewState,
    status: String,
}

/// Entry point used by `pascal gui`.
pub fn run(initial_file: Option<PathBuf>) -> eframe::Result<()> {
    let options = eframe::NativeOptions {
        viewport: egui::ViewportBuilder::default()
            .with_title("Pascal IDE")
            .with_inner_size([1440.0, 900.0])
            .with_min_inner_size([900.0, 600.0]),
        ..Default::default()
    };
    eframe::run_native(
        "pascal-ide",
        options,
        Box::new(|_cc| Ok(Box::new(GuiApp::new(initial_file)))),
    )
}

impl GuiApp {
    fn new(initial_file: Option<PathBuf>) -> GuiApp {
        let mut files = Vec::new();
        let root = initial_file
            .as_ref()
            .and_then(|p| p.parent().map(|d| d.to_path_buf()))
            .unwrap_or_else(|| std::env::current_dir().unwrap_or_else(|_| PathBuf::from(".")));

        if let Some(path) = initial_file {
            match SourceFile::load(&path) {
                Ok(f) => files.push(f),
                Err(_) => {
                    // File may not exist yet — open an empty buffer for it.
                    files.push(SourceFile {
                        path,
                        text: String::new(),
                        dirty: true,
                        form: None,
                        form_dirty: false,
                    });
                }
            }
        }

        let project_files = editor::scan_pascal_files(&root);
        GuiApp {
            files,
            active: 0,
            root,
            project_files,
            view: View::Code,
            messages: Vec::new(),
            runner: None,
            sel: None,
            placing: None,
            name_buf: String::new(),
            preview_open: false,
            preview_state: PreviewState::default(),
            status: "Ready".to_string(),
        }
    }

    // ------------------------------------------------------------------
    // File actions
    // ------------------------------------------------------------------

    fn open_file(&mut self, path: PathBuf) {
        if let Some(idx) = self.files.iter().position(|f| f.path == path) {
            self.active = idx;
            return;
        }
        match SourceFile::load(&path) {
            Ok(f) => {
                self.files.push(f);
                self.active = self.files.len() - 1;
                self.status = format!("Opened {}", path.display());
            }
            Err(e) => self
                .messages
                .push(format!("Error opening {}: {}", path.display(), e)),
        }
    }

    fn pick_open_file(&mut self) {
        if let Some(path) = rfd::FileDialog::new()
            .add_filter("Pascal source", &["pas"])
            .pick_file()
        {
            self.open_file(path);
        }
    }

    fn pick_open_project(&mut self) {
        if let Some(dir) = rfd::FileDialog::new().pick_folder() {
            self.root = dir;
            self.project_files = editor::scan_pascal_files(&self.root);
            self.messages
                .push(format!("Project: {}", self.root.display()));
        }
    }

    fn save_active(&mut self) {
        if self.files.is_empty() {
            return;
        }
        if self.files[self.active].path == PathBuf::from("untitled.pas") {
            self.save_active_as();
            return;
        }
        match self.files[self.active].save() {
            Ok(()) => self.status = "Saved".to_string(),
            Err(e) => self.messages.push(format!("Save failed: {}", e)),
        }
    }

    fn save_active_as(&mut self) {
        if self.files.is_empty() {
            return;
        }
        let default_name = self.files[self.active].name();
        if let Some(path) = rfd::FileDialog::new()
            .add_filter("Pascal source", &["pas"])
            .set_file_name(&default_name)
            .save_file()
        {
            let text = self.files[self.active].text.clone();
            let form = self.files[self.active].form.take();
            let mut f = SourceFile {
                path: path.clone(),
                text,
                dirty: true,
                form,
                form_dirty: false,
            };
            match f.save() {
                Ok(()) => {
                    self.files[self.active] = f;
                    self.status = format!("Saved {}", path.display());
                }
                Err(e) => self.messages.push(format!("Save failed: {}", e)),
            }
        }
    }

    /// Ensure the buffer is on disk, then spawn `pascal run|compile`.
    fn run_or_compile(&mut self, compile: bool) {
        if self.runner.is_some() {
            self.messages
                .push("A process is already running — press Stop first.".into());
            return;
        }
        if self.files.is_empty() {
            return;
        }
        self.save_active();
        let path = self.files[self.active].path.clone();
        let result = if compile {
            runner::compile_file(&path)
        } else {
            runner::run_file(&path)
        };
        match result {
            Ok(r) => {
                let verb = if compile { "Compiling" } else { "Running" };
                self.messages
                    .push(format!("--- {} {} ---", verb, path.display()));
                self.runner = Some(r);
                self.status = format!("{} {}", verb, path.display());
            }
            Err(e) => self.messages.push(format!("Failed to spawn pascal: {}", e)),
        }
    }

    fn poll_runner(&mut self) {
        let Some(r) = self.runner.as_mut() else {
            return;
        };
        while let Ok(ev) = r.rx.try_recv() {
            match ev {
                runner::RunEvent::Line { text, stderr } => {
                    self.messages.push(if stderr {
                        format!("stderr: {}", text)
                    } else {
                        text
                    });
                }
            }
        }
        if let Some(code) = r.poll() {
            self.messages
                .push(format!("--- exited with code {} ---", code));
            self.runner = None;
            self.status = "Ready".to_string();
        }
    }

    // ------------------------------------------------------------------
    // Designer helpers
    // ------------------------------------------------------------------

    /// Insert (or reuse) an event-handler stub in the active source file and
    /// wire it to the component's `OnClick` event.
    fn ensure_click_handler(&mut self, control_name: &str) {
        if self.files.is_empty() {
            return;
        }
        let idx = self.active;
        let handler = format!("{}Click", control_name);

        // Wire the event in the form model.
        let mut form = match self.files[idx].form.take() {
            Some(f) => f,
            None => {
                self.files[idx].form = None;
                return;
            }
        };
        let mut wired = false;
        for control in &mut form.controls {
            if control.name == control_name {
                let entry = control.events.entry("OnClick".to_string()).or_default();
                if entry.is_empty() {
                    *entry = handler.clone();
                }
                wired = true;
            }
        }
        self.files[idx].form = Some(form);
        self.files[idx].form_dirty = true;
        if !wired {
            return;
        }

        // Insert a stub procedure into the source if not already present.
        let text = &mut self.files[idx].text;
        if text.contains(&format!("procedure {}(", handler)) {
            return;
        }
        let stub = format!(
            "procedure {}(Sender: TObject);\nbegin\n  {{ TODO: implement {} }}\nend;\n\n",
            handler, handler
        );
        // Insert before the main 'begin' of the program body when possible.
        if let Some(pos) = text.rfind("\nbegin") {
            text.insert_str(pos + 1, &stub);
        } else {
            text.push_str(&stub);
        }
        self.files[idx].dirty = true;
        self.messages.push(format!("Created handler {}", handler));
    }

    // ------------------------------------------------------------------
    // UI
    // ------------------------------------------------------------------

    fn handle_shortcuts(&mut self, ctx: &egui::Context) {
        if ctx.input(|i| i.key_pressed(egui::Key::Escape)) && self.placing.is_some() {
            self.placing = None;
        }
        if ctx.input(|i| i.modifiers.ctrl && i.key_pressed(egui::Key::S)) {
            self.save_active();
        }
        if ctx.input(|i| i.modifiers.ctrl && i.key_pressed(egui::Key::O)) {
            self.pick_open_file();
        }
        if ctx.input(|i| i.key_pressed(egui::Key::F9)) {
            self.run_or_compile(false);
        }
        if ctx.input(|i| i.key_pressed(egui::Key::F12)) {
            self.view = match self.view {
                View::Code => View::Design,
                View::Design => View::Code,
            };
        }
        if ctx.input(|i| i.key_pressed(egui::Key::Delete))
            && self.view == View::Design
            && self.sel.is_some()
        {
            if let Some(file) = self.files.get_mut(self.active) {
                if let Some(form) = file.form.as_mut() {
                    if let Some(i) = self.sel.take() {
                        form.remove_control(i);
                        file.form_dirty = true;
                    }
                }
            }
        }
    }

    fn menu_and_toolbar(&mut self, ui: &mut egui::Ui) {
        ui.horizontal(|ui| {
            ui.menu_button("File", |ui| {
                if ui.button("Open File…").clicked() {
                    self.pick_open_file();
                    ui.close();
                }
                if ui.button("Open Project…").clicked() {
                    self.pick_open_project();
                    ui.close();
                }
                ui.separator();
                if ui.button("Save").clicked() {
                    self.save_active();
                    ui.close();
                }
                if ui.button("Save As…").clicked() {
                    self.save_active_as();
                    ui.close();
                }
                ui.separator();
                if ui.button("Exit").clicked() {
                    ui.ctx().send_viewport_cmd(egui::ViewportCommand::Close);
                }
            });
            ui.menu_button("Run", |ui| {
                if ui.button("Run  (F9)").clicked() {
                    self.run_or_compile(false);
                    ui.close();
                }
                if ui.button("Compile").clicked() {
                    self.run_or_compile(true);
                    ui.close();
                }
                if ui.button("Stop").clicked() {
                    if let Some(r) = self.runner.as_mut() {
                        r.kill();
                    }
                    self.runner = None;
                    ui.close();
                }
                ui.separator();
                let label = match self.view {
                    View::Code => "Switch to Design (F12)",
                    View::Design => "Switch to Code (F12)",
                };
                if ui.button(label).clicked() {
                    self.view = match self.view {
                        View::Code => View::Design,
                        View::Design => View::Code,
                    };
                    ui.close();
                }
            });
            ui.menu_button("Help", |ui| {
                if ui.button("About Pascal IDE").clicked() {
                    self.messages
                        .push("pascal-rs IDE — egui front-end for the pascal compiler".into());
                    ui.close();
                }
            });
        });

        ui.horizontal(|ui| {
            if ui.button("Open").clicked() {
                self.pick_open_file();
            }
            if ui.button("Save").clicked() {
                self.save_active();
            }
            if ui
                .add_enabled(self.runner.is_none(), egui::Button::new("Run (F9)"))
                .clicked()
            {
                self.run_or_compile(false);
            }
            if ui
                .add_enabled(self.runner.is_none(), egui::Button::new("Compile"))
                .clicked()
            {
                self.run_or_compile(true);
            }
            if ui
                .add_enabled(self.runner.is_some(), egui::Button::new("Stop"))
                .clicked()
            {
                if let Some(r) = self.runner.as_mut() {
                    r.kill();
                }
                self.runner = None;
            }
            ui.separator();
            let label = match self.view {
                View::Code => "Design",
                View::Design => "Code",
            };
            if ui.button(label).clicked() {
                self.view = match self.view {
                    View::Code => View::Design,
                    View::Design => View::Code,
                };
            }
            if self.view == View::Design && ui.button("Preview").clicked() {
                self.preview_open = true;
            }
            let status = self.status.clone();
            ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                ui.label(egui::RichText::new(status).weak().small());
            });
        });
    }

    fn project_panel(&mut self, ui: &mut egui::Ui) {
        ui.horizontal(|ui| {
            ui.label(egui::RichText::new("Project").strong());
            if ui.small_button("↻").clicked() {
                self.project_files = editor::scan_pascal_files(&self.root);
            }
        });
        ui.label(
            egui::RichText::new(self.root.display().to_string())
                .weak()
                .small(),
        );
        ui.separator();
        egui::ScrollArea::vertical().show(ui, |ui| {
            for path in self.project_files.clone() {
                let name = path
                    .file_name()
                    .map(|n| n.to_string_lossy().into_owned())
                    .unwrap_or_default();
                let active_idx = self.files.iter().position(|f| f.path == path);
                let is_open = active_idx.is_some();
                let is_active = active_idx == Some(self.active);
                let label = if is_open {
                    egui::RichText::new(format!("● {}", name))
                } else {
                    egui::RichText::new(name)
                };
                if ui.selectable_label(is_active, label).clicked() {
                    self.open_file(path);
                }
            }
            if self.project_files.is_empty() {
                ui.label(egui::RichText::new("No .pas files found").weak());
            }
        });
    }

    fn messages_panel(&mut self, ui: &mut egui::Ui) {
        ui.horizontal(|ui| {
            ui.label(egui::RichText::new("Messages").strong());
            if ui.small_button("Clear").clicked() {
                self.messages.clear();
            }
            if self.runner.is_some() {
                ui.spinner();
                ui.label("running…");
            }
        });
        egui::ScrollArea::vertical()
            .stick_to_bottom(true)
            .auto_shrink([false, false])
            .show(ui, |ui| {
                for line in &self.messages {
                    ui.monospace(line);
                }
            });
    }

    fn code_view(&mut self, ui: &mut egui::Ui) {
        if self.files.is_empty() {
            ui.centered_and_justified(|ui| {
                ui.vertical_centered(|ui| {
                    ui.add_space(60.0);
                    ui.heading("Pascal IDE");
                    ui.label("Open a .pas file or a project folder to begin.");
                    ui.add_space(12.0);
                    if ui.button("Open File…").clicked() {
                        self.pick_open_file();
                    }
                    if ui.button("Open Project…").clicked() {
                        self.pick_open_project();
                    }
                });
            });
            return;
        }

        // Tabs.
        ui.horizontal_wrapped(|ui| {
            for (i, f) in self.files.iter().enumerate() {
                let mut label = f.name();
                if f.dirty || f.form_dirty {
                    label.push_str(" *");
                }
                if ui.selectable_label(self.active == i, label).clicked() {
                    self.active = i;
                }
            }
        });
        ui.separator();

        let file = &mut self.files[self.active];
        let output = egui::TextEdit::multiline(&mut file.text)
            .desired_rows(30)
            .layouter(&editor::pascal_layouter)
            .show(ui);

        // Status: line/col from the cursor when the editor has one.
        if let Some(range) = output.cursor_range {
            let (line, col) = editor::char_index_to_line_col(&file.text, range.primary.index.0);
            self.status = format!("Ln {}, Col {}", line, col);
        }
    }

    fn design_view(&mut self, ui: &mut egui::Ui) {
        if self.files.is_empty() {
            ui.centered_and_justified(|ui| {
                ui.label("Open a .pas file first — forms are designed per source file.");
            });
            return;
        }
        let idx = self.active;

        if self.files[idx].form.is_none() {
            ui.centered_and_justified(|ui| {
                ui.vertical_centered(|ui| {
                    ui.add_space(40.0);
                    ui.heading("Form Designer");
                    ui.label("No form is bound to this file yet.");
                    ui.add_space(8.0);
                    if ui.button("New Form").clicked() {
                        let name = self.files[idx]
                            .path
                            .file_stem()
                            .map(|s| s.to_string_lossy().into_owned())
                            .unwrap_or_else(|| "Form1".into());
                        self.files[idx].form = Some(FormModel::new(name));
                        self.files[idx].form_dirty = true;
                    }
                    if FormModel::load(&self.files[idx].path).is_some() {
                        ui.label("A saved form definition exists for this file.");
                        if ui.button("Load Form").clicked() {
                            self.files[idx].form = FormModel::load(&self.files[idx].path);
                        }
                    }
                });
            });
            return;
        }

        // Take the form out so the designer can mutably borrow it while the
        // rest of `self` stays usable.
        let mut form = self.files[idx].form.take().unwrap();
        let mut sel = self.sel;
        let mut placing = self.placing;
        let mut name_buf = std::mem::take(&mut self.name_buf);

        let out = designer::show_designer(ui, &mut form, &mut sel, &mut placing, &mut name_buf);

        self.sel = sel;
        self.placing = placing;
        self.name_buf = name_buf;

        if let Some((kind, x, y)) = out.place {
            let new_idx = form.add_control_at(kind, x, y);
            self.sel = Some(new_idx);
            self.placing = None;
            self.files[idx].form_dirty = true;
        }
        self.files[idx].form_dirty = true;
        if let Some(control_name) = out.open_handler {
            // Put the form back before wiring the handler.
            self.files[idx].form = Some(form);
            self.ensure_click_handler(&control_name);
            return;
        }
        self.files[idx].form = Some(form);
    }
}

impl eframe::App for GuiApp {
    fn ui(&mut self, ui: &mut egui::Ui, _frame: &mut eframe::Frame) {
        self.poll_runner();
        self.handle_shortcuts(ui.ctx());

        // Menu + toolbar.
        egui::Panel::top("menu_bar").show(ui, |ui| self.menu_and_toolbar(ui));

        // Project tree.
        egui::Panel::left("project_panel")
            .default_width(200.0)
            .width_range(140.0..=400.0)
            .show(ui, |ui| self.project_panel(ui));

        // Messages.
        egui::Panel::bottom("messages_panel")
            .default_height(140.0)
            .height_range(60.0..=400.0)
            .resizable(true)
            .show(ui, |ui| self.messages_panel(ui));

        // Center.
        egui::CentralPanel::default().show(ui, |ui| match self.view {
            View::Code => self.code_view(ui),
            View::Design => self.design_view(ui),
        });

        // Live form preview window.
        if self.preview_open {
            if let Some(form) = self.files.get(self.active).and_then(|f| f.form.clone()) {
                designer::show_preview(
                    ui.ctx(),
                    &form,
                    &mut self.preview_state,
                    &mut self.messages,
                    &mut self.preview_open,
                );
            } else {
                self.preview_open = false;
            }
        }
    }
}
