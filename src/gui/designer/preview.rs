//! Live form preview: renders the designed form with real egui widgets so it
//! can be run interactively inside the IDE — the Delphi "Run" experience for
//! the designer, independent of the Pascal GUI runtime.

use super::model::{Control, ControlKind, FormModel, PropValue};
use std::collections::BTreeMap;

/// Mutable widget state for the preview (text contents, check states, …).
#[derive(Default)]
pub struct PreviewState {
    pub texts: BTreeMap<String, String>,
    pub checks: BTreeMap<String, bool>,
    pub selected: BTreeMap<String, usize>,
}

impl PreviewState {
    fn text(&mut self, name: &str, initial: &str) -> &mut String {
        self.texts
            .entry(name.to_string())
            .or_insert_with(|| initial.to_string())
    }

    fn check(&mut self, name: &str, initial: bool) -> &mut bool {
        self.checks.entry(name.to_string()).or_insert(initial)
    }

    fn selected(&mut self, name: &str) -> &mut usize {
        self.selected.entry(name.to_string()).or_insert(0)
    }
}

/// Show the preview window. Fired events are appended to `messages`.
pub fn show_preview(
    ctx: &egui::Context,
    form: &FormModel,
    state: &mut PreviewState,
    messages: &mut Vec<String>,
    open: &mut bool,
) {
    egui::Window::new(format!("{} — Preview", form.name))
        .open(open)
        .default_size(egui::vec2(
            form.width as f32 + 40.0,
            form.height as f32 + 80.0,
        ))
        .show(ctx, |ui| {
            ui.label(
                egui::RichText::new("Design-time preview — events are logged, not executed")
                    .small()
                    .weak(),
            );
            ui.separator();
            let size = egui::vec2(form.width.max(50) as f32, form.height.max(50) as f32);
            let (rect, _) = ui.allocate_exact_size(size, egui::Sense::hover());
            ui.painter().rect_filled(
                rect,
                egui::CornerRadius::ZERO,
                egui::Color32::from_rgb(240, 240, 240),
            );

            for control in &form.controls {
                if !control.bool_prop("Visible") {
                    continue;
                }
                let c_rect = egui::Rect::from_min_size(
                    rect.min + egui::vec2(control.left() as f32, control.top() as f32),
                    egui::vec2(
                        control.width().max(8) as f32,
                        control.height().max(8) as f32,
                    ),
                );
                draw_control(ui, c_rect, control, state, messages);
            }
        });
}

fn draw_control(
    ui: &mut egui::Ui,
    rect: egui::Rect,
    control: &Control,
    state: &mut PreviewState,
    messages: &mut Vec<String>,
) {
    let enabled = control.bool_prop("Enabled");
    let mut fired: Option<String> = None;

    // Widgets that look best centered inside their design-time rectangle.
    let centered = matches!(
        control.kind,
        ControlKind::Button | ControlKind::Label | ControlKind::CheckBox | ControlKind::RadioButton
    );
    let layout = if centered {
        egui::Layout::centered_and_justified(egui::Direction::LeftToRight)
    } else {
        egui::Layout::top_down(egui::Align::Min)
    };

    // Child UI confined to the component's design-time rectangle.
    let mut content = |ui: &mut egui::Ui| match control.kind {
        ControlKind::Button => {
            if ui
                .add_enabled(enabled, egui::Button::new(control.text_prop("Caption")))
                .clicked()
            {
                fired = Some("OnClick".to_string());
            }
        }
        ControlKind::Label => {
            ui.label(egui::RichText::new(control.text_prop("Caption")));
        }
        ControlKind::Edit => {
            let initial = control.text_prop("Text");
            let text = state.text(&control.name, &initial);
            let mut te = egui::TextEdit::singleline(text);
            if control.bool_prop("ReadOnly") {
                te = te.interactive(false);
            }
            ui.add_enabled(enabled, te);
        }
        ControlKind::Memo => {
            let initial = control.text_prop("Text");
            let text = state.text(&control.name, &initial);
            let mut te = egui::TextEdit::multiline(text);
            if control.bool_prop("ReadOnly") {
                te = te.interactive(false);
            }
            ui.add_enabled(enabled, te);
        }
        ControlKind::CheckBox => {
            let initial = control.bool_prop("Checked");
            let b = state.check(&control.name, initial);
            ui.add_enabled(
                enabled,
                egui::Checkbox::new(b, control.text_prop("Caption")),
            );
        }
        ControlKind::RadioButton => {
            let initial = control.bool_prop("Checked");
            let b = state.check(&control.name, initial);
            let resp = ui.add_enabled(
                enabled,
                egui::RadioButton::new(*b, control.text_prop("Caption")),
            );
            if resp.clicked() {
                *b = true;
            }
        }
        ControlKind::ListBox => {
            let items: Vec<String> = control
                .text_prop("Items")
                .lines()
                .map(|s| s.to_string())
                .collect();
            if items.is_empty() {
                ui.label("(empty)");
            } else {
                let sel = state.selected(&control.name);
                *sel = (*sel).min(items.len() - 1);
                egui::ComboBox::from_id_salt(("preview_list", &control.name))
                    .selected_text(&items[*sel])
                    .show_ui(ui, |ui| {
                        for (idx, item) in items.iter().enumerate() {
                            if ui.selectable_label(*sel == idx, item).clicked() {
                                *sel = idx;
                            }
                        }
                    });
            }
        }
        ControlKind::ComboBox => {
            let items: Vec<String> = control
                .text_prop("Items")
                .lines()
                .map(|s| s.to_string())
                .collect();
            let sel = state.selected(&control.name);
            *sel = (*sel).min(items.len().saturating_sub(1));
            egui::ComboBox::from_id_salt(("preview_combo", &control.name))
                .selected_text(if items.is_empty() { "" } else { &items[*sel] })
                .show_ui(ui, |ui| {
                    for (idx, item) in items.iter().enumerate() {
                        if ui.selectable_label(*sel == idx, item).clicked() {
                            *sel = idx;
                        }
                    }
                });
        }
        ControlKind::Panel | ControlKind::GroupBox => {
            // Containers: paint background and show caption for group boxes.
            let color = match control.prop("Color") {
                PropValue::Color(s) => {
                    egui::Color32::from_hex(&s).unwrap_or(egui::Color32::from_rgb(212, 208, 200))
                }
                _ => egui::Color32::from_rgb(212, 208, 200),
            };
            ui.painter()
                .rect_filled(rect, egui::CornerRadius::ZERO, color);
            if control.kind == ControlKind::GroupBox {
                ui.label(egui::RichText::new(control.text_prop("Caption")).weak());
            }
        }
    };

    ui.scope_builder(
        egui::UiBuilder::new()
            .id_salt(&control.name)
            .max_rect(rect)
            .layout(layout),
        content,
    );

    if let Some(event) = fired {
        let handler = control.events.get(&event).cloned().unwrap_or_default();
        if handler.is_empty() {
            messages.push(format!("{}.{} (no handler assigned)", control.name, event));
        } else {
            messages.push(format!("{}.{} -> {}", control.name, event, handler));
        }
    }
}
