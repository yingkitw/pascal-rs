//! Object Inspector: Delphi-style property grid for the selected component
//! (or the form itself when nothing is selected).

use super::model::{FormModel, PropKind, PropValue, props_for};
use egui::Color32;

/// Show the inspector panel. `name_buf` is the app-owned rename buffer for
/// the selected component's `Name` property.
pub fn show_inspector(
    ui: &mut egui::Ui,
    form: &mut FormModel,
    sel: Option<usize>,
    name_buf: &mut String,
) {
    egui::ScrollArea::vertical()
        .id_salt("inspector")
        .auto_shrink([false, false])
        .show(ui, |ui| {
            ui.label(egui::RichText::new("Object Inspector").strong());
            ui.separator();
            match sel {
                Some(i) if i < form.controls.len() => {
                    show_control(ui, form, i, name_buf);
                }
                _ => show_form(ui, form),
            }
        });
}

fn header(ui: &mut egui::Ui, title: &str) {
    ui.label(egui::RichText::new(title).small().weak());
}

fn show_form(ui: &mut egui::Ui, form: &mut FormModel) {
    header(ui, "Form");
    ui.horizontal(|ui| {
        ui.label("Name");
        ui.text_edit_singleline(&mut form.name);
    });
    ui.horizontal(|ui| {
        ui.label("Width");
        let mut w = form.width;
        if ui
            .add(egui::DragValue::new(&mut w).speed(4).range(50.0..=4000.0))
            .changed()
        {
            form.width = w.clamp(50, 4000);
        }
        ui.label("Height");
        let mut h = form.height;
        if ui
            .add(egui::DragValue::new(&mut h).speed(4).range(50.0..=4000.0))
            .changed()
        {
            form.height = h.clamp(50, 4000);
        }
    });
    ui.add_space(8.0);
    ui.label(
        egui::RichText::new("Select a component on the canvas\nto edit its properties.")
            .small()
            .weak(),
    );
}

fn show_control(ui: &mut egui::Ui, form: &mut FormModel, i: usize, name_buf: &mut String) {
    let kind = form.controls[i].kind;

    header(
        ui,
        &format!("{} ({})", form.controls[i].name, kind.pascal_type()),
    );

    // Name property with rename-on-change semantics.
    if *name_buf != form.controls[i].name {
        *name_buf = form.controls[i].name.clone();
    }
    ui.horizontal(|ui| {
        ui.label("Name");
        if ui.text_edit_singleline(name_buf).changed() {
            form.rename_control(i, name_buf.clone());
            // If the rename was rejected (duplicate/invalid), resync buffer.
            if form.controls[i].name != *name_buf {
                *name_buf = form.controls[i].name.clone();
            }
        }
    });
    ui.separator();

    // Property rows.
    for spec in props_for(kind) {
        if spec.name == "Name" {
            continue;
        }
        ui.horizontal(|ui| {
            ui.label(egui::RichText::new(spec.name).monospace());
            edit_prop(ui, form, i, spec.name, spec.kind, spec.default.clone());
        });
    }

    // Events section.
    ui.add_space(6.0);
    ui.separator();
    header(ui, "Events");
    for event in kind.events() {
        ui.horizontal(|ui| {
            ui.label(egui::RichText::new(*event).monospace());
            let handler = form.controls[i]
                .events
                .entry(event.to_string())
                .or_default()
                .clone();
            let mut buf = handler;
            if ui
                .add(egui::TextEdit::singleline(&mut buf).desired_width(110.0))
                .changed()
            {
                let sanitized: String = buf
                    .chars()
                    .filter(|c| c.is_alphanumeric() || *c == '_')
                    .collect();
                form.controls[i].events.insert(event.to_string(), sanitized);
            }
        });
    }
    ui.label(
        egui::RichText::new(
            "Double-click a component on the canvas\nto create its OnClick handler.",
        )
        .small()
        .weak(),
    );
}

fn current_value(form: &FormModel, i: usize, name: &str, default: &PropValue) -> PropValue {
    form.controls[i]
        .props
        .get(name)
        .cloned()
        .unwrap_or_else(|| default.clone())
}

fn edit_prop(
    ui: &mut egui::Ui,
    form: &mut FormModel,
    i: usize,
    name: &str,
    kind: PropKind,
    default: PropValue,
) {
    let value = current_value(form, i, name, &default);
    match kind {
        PropKind::Text => {
            let mut s = value.to_text();
            if ui.text_edit_singleline(&mut s).changed() {
                form.controls[i].set_prop(name, PropValue::Text(s));
            }
        }
        PropKind::Int => {
            let mut v = value.as_int();
            if ui.add(egui::DragValue::new(&mut v).speed(1)).changed() {
                form.controls[i].set_prop(name, PropValue::Int(v));
            }
        }
        PropKind::Bool => {
            let mut b = value.as_bool();
            if ui.checkbox(&mut b, "").changed() {
                form.controls[i].set_prop(name, PropValue::Bool(b));
            }
        }
        PropKind::Color => {
            let mut color = parse_hex(&value.to_text());
            if egui::color_picker::color_edit_button_srgba(
                ui,
                &mut color,
                egui::color_picker::Alpha::OnlyBlend,
            )
            .changed()
            {
                form.controls[i].set_prop(
                    name,
                    PropValue::Color(format!(
                        "#{:02x}{:02x}{:02x}",
                        color.r(),
                        color.g(),
                        color.b()
                    )),
                );
            }
        }
        PropKind::Enum(choices) => {
            let current = value.to_text();
            egui::ComboBox::from_id_salt(("prop", name))
                .selected_text(&current)
                .show_ui(ui, |ui| {
                    for choice in choices {
                        if ui.selectable_label(current == *choice, *choice).clicked() {
                            form.controls[i].set_prop(name, PropValue::Text(choice.to_string()));
                        }
                    }
                });
        }
    }
}

fn parse_hex(s: &str) -> Color32 {
    Color32::from_hex(s).unwrap_or(Color32::from_rgb(212, 208, 200))
}
