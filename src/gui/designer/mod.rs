//! Visual form designer: component palette, design canvas, Object Inspector,
//! Delphi-style code generation, and a live preview window.

mod canvas;
mod codegen;
mod dfm;
mod inspector;
mod model;
mod preview;

pub use canvas::{show_canvas, show_palette};
pub use codegen::{generate_dfm, generate_runnable_program, generate_unit};
pub use dfm::{DfmError, parse_dfm};
pub use inspector::show_inspector;
pub use model::{Control, ControlKind, FormModel, PropKind, PropSpec, PropValue, props_for};
pub use preview::{PreviewState, show_preview};

/// Actions the designer wants the app to perform this frame.
#[derive(Default)]
pub struct DesignerOutput {
    /// A palette kind was click-placed on the canvas at form-relative coords.
    pub place: Option<(ControlKind, i32, i32)>,
    /// A component was double-clicked — open/create its default handler.
    pub open_handler: Option<String>,
}

/// Show the complete designer view (palette | canvas | inspector) inside the
/// central panel.
pub fn show_designer(
    ui: &mut egui::Ui,
    form: &mut FormModel,
    sel: &mut Option<usize>,
    placing: &mut Option<ControlKind>,
    name_buf: &mut String,
) -> DesignerOutput {
    let mut out = DesignerOutput::default();

    ui.horizontal(|ui| {
        // Left: component palette.
        egui::Panel::left("palette")
            .resizable(false)
            .exact_size(110.0)
            .frame(egui::Frame::NONE)
            .show(ui, |ui| {
                show_palette(ui, placing);
            });

        // Center: canvas.
        egui::CentralPanel::default().show(ui, |ui| {
            ui.add_space(2.0);
            if let Some(kind) = *placing {
                ui.label(
                    egui::RichText::new(format!(
                        "Placing {} — click on the form",
                        kind.pascal_type()
                    ))
                    .small()
                    .weak(),
                );
            }
            let result = show_canvas(ui, form, sel, *placing);
            if let Some((x, y)) = result.place_at
                && let Some(kind) = *placing
            {
                out.place = Some((kind, x, y));
            }
            out.open_handler = result.open_handler;
        });

        // Right: object inspector.
        egui::Panel::right("inspector")
            .resizable(true)
            .default_size(230.0)
            .show(ui, |ui| {
                show_inspector(ui, form, *sel, name_buf);
            });
    });

    out
}
