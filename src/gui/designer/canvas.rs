//! Form designer canvas: paints the form and its controls, and handles
//! selection, drag-move, resize, click-to-place, and double-click events.

use super::model::{Control, ControlKind, FormModel, PropValue};
use egui::{Align2, Color32, CornerRadius, FontId, Pos2, Rect, Sense, Stroke, StrokeKind, Vec2};

/// Designer-local palette: forms are always rendered light so they look the
/// same regardless of the IDE theme.
const FORM_BG: Color32 = Color32::from_rgb(240, 240, 240);
const FORM_BORDER: Color32 = Color32::from_rgb(128, 128, 128);
const CONTROL_BG: Color32 = Color32::from_rgb(225, 225, 225);
const CONTROL_BORDER: Color32 = Color32::from_rgb(100, 100, 100);
const TEXT_COLOR: Color32 = Color32::from_rgb(20, 20, 20);
const FIELD_BG: Color32 = Color32::from_rgb(255, 255, 255);
const SELECTION: Color32 = Color32::from_rgb(0, 90, 200);

/// Result of one canvas frame — actions the app must perform.
#[derive(Default)]
pub struct CanvasOutput {
    /// Palette click-to-place: form-relative position where a control was dropped.
    pub place_at: Option<(i32, i32)>,
    /// Component name double-clicked (create/open its default event handler).
    pub open_handler: Option<String>,
}

fn parse_color(s: &str, fallback: Color32) -> Color32 {
    Color32::from_hex(s).unwrap_or(fallback)
}

fn control_rect(form_rect: Rect, c: &Control) -> Rect {
    Rect::from_min_size(
        Pos2::new(
            form_rect.min.x + c.left() as f32,
            form_rect.min.y + c.top() as f32,
        ),
        Vec2::new(c.width().max(8) as f32, c.height().max(8) as f32),
    )
}

/// Show the scrollable design surface. `placing` is the palette kind waiting
/// for a canvas click (click-to-place mode).
pub fn show_canvas(
    ui: &mut egui::Ui,
    form: &mut FormModel,
    sel: &mut Option<usize>,
    placing: Option<ControlKind>,
) -> CanvasOutput {
    let mut out = CanvasOutput::default();

    egui::ScrollArea::both()
        .id_salt("designer_canvas")
        .auto_shrink([false, false])
        .show(ui, |ui| {
            let size = Vec2::new(form.width.max(50) as f32, form.height.max(50) as f32);
            // Allocate the form surface; this response is registered first so
            // controls registered later win overlapping hit regions.
            let (form_rect, bg) = ui.allocate_exact_size(size, Sense::click());

            if bg.clicked() {
                if let Some(_kind) = placing {
                    if let Some(p) = ui.input(|i| i.pointer.hover_pos()) {
                        out.place_at = Some((
                            (p.x - form_rect.min.x) as i32,
                            (p.y - form_rect.min.y) as i32,
                        ));
                    }
                } else {
                    *sel = None;
                }
            }

            paint_form(ui, form_rect, form);

            for i in 0..form.controls.len() {
                if !form.controls[i].bool_prop("Visible") {
                    continue;
                }
                let control = form.controls[i].clone();
                let rect = control_rect(form_rect, &control);
                let id = ui.scope_id().with(("ctrl", i));
                let resp = ui.interact(rect, id, Sense::click_and_drag());

                if resp.clicked() {
                    *sel = Some(i);
                }
                if resp.double_clicked() {
                    out.open_handler = Some(control.name.clone());
                }
                if resp.dragged() {
                    let d = resp.drag_delta();
                    if d != Vec2::ZERO {
                        let mut c = form.controls[i].clone();
                        c.set_prop("Left", PropValue::Int(c.left() + d.x.round() as i32));
                        c.set_prop("Top", PropValue::Int(c.top() + d.y.round() as i32));
                        form.controls[i] = c;
                    }
                }

                // Resize handle on the selected control (registered after the
                // body so it wins its own hit region).
                if *sel == Some(i) {
                    let handle = Rect::from_min_size(
                        rect.right_bottom() - Vec2::splat(8.0),
                        Vec2::splat(8.0),
                    );
                    let hresp = ui.interact(handle, id.with("resize"), Sense::drag());
                    if hresp.dragged() {
                        let d = hresp.drag_delta();
                        let mut c = form.controls[i].clone();
                        c.set_prop(
                            "Width",
                            PropValue::Int((c.width() + d.x.round() as i32).max(8)),
                        );
                        c.set_prop(
                            "Height",
                            PropValue::Int((c.height() + d.y.round() as i32).max(8)),
                        );
                        form.controls[i] = c;
                    }
                }

                // Re-read after any drag/resize mutation so painting is current.
                let current = form.controls[i].clone();
                let current_rect = control_rect(form_rect, &current);
                let selected = *sel == Some(i);
                paint_control(ui, current_rect, &current, selected);
                if selected {
                    paint_selection(ui, current_rect);
                    paint_resize_handle(ui, current_rect);
                }
            }
        });

    out
}

fn paint_form(ui: &egui::Ui, rect: Rect, form: &FormModel) {
    let p = ui.painter();
    p.rect_filled(rect, CornerRadius::ZERO, FORM_BG);
    p.rect_stroke(
        rect,
        CornerRadius::ZERO,
        Stroke::new(1.0, FORM_BORDER),
        StrokeKind::Inside,
    );
    // Form caption bar, Delphi-style.
    let bar = Rect::from_min_size(rect.min, Vec2::new(rect.width(), 20.0));
    p.rect_filled(bar, CornerRadius::ZERO, Color32::from_rgb(60, 60, 60));
    p.text(
        bar.left_center() + Vec2::new(6.0, 0.0),
        Align2::LEFT_CENTER,
        &form.name,
        FontId::proportional(12.0),
        Color32::WHITE,
    );
}

fn paint_selection(ui: &egui::Ui, rect: Rect) {
    ui.painter().rect_stroke(
        rect.expand(1.0),
        CornerRadius::ZERO,
        Stroke::new(1.5, SELECTION),
        StrokeKind::Outside,
    );
}

fn paint_resize_handle(ui: &egui::Ui, rect: Rect) {
    let p = ui.painter();
    let h = Rect::from_min_size(rect.right_bottom() - Vec2::splat(7.0), Vec2::splat(7.0));
    p.rect_filled(h, CornerRadius::ZERO, SELECTION);
    p.line_segment(
        [
            h.left_top() + Vec2::new(2.0, 5.0),
            h.right_bottom() - Vec2::new(2.0, 2.0),
        ],
        Stroke::new(1.0, Color32::WHITE),
    );
}

fn caption_text(ui: &egui::Ui, text: &str, size: f32) -> std::sync::Arc<egui::Galley> {
    ui.painter()
        .layout_no_wrap(text.to_string(), FontId::proportional(size), TEXT_COLOR)
}

fn paint_centered(ui: &egui::Ui, rect: Rect, text: &str) {
    let g = caption_text(ui, text, 13.0);
    let pos = rect.center() - g.size() * 0.5;
    ui.painter().galley(pos, g, TEXT_COLOR);
}

fn paint_control(ui: &egui::Ui, rect: Rect, c: &Control, _selected: bool) {
    let p = ui.painter();
    let enabled = c.bool_prop("Enabled");
    let alpha = if enabled { 255 } else { 140 };

    match c.kind {
        ControlKind::Panel => {
            let color = parse_color(&c.text_prop("Color"), CONTROL_BG);
            p.rect_filled(
                rect,
                CornerRadius::ZERO,
                color.gamma_multiply(alpha as f32 / 255.0),
            );
            p.rect_stroke(
                rect,
                CornerRadius::ZERO,
                Stroke::new(1.0, CONTROL_BORDER),
                StrokeKind::Inside,
            );
        }
        ControlKind::GroupBox => {
            p.rect_stroke(
                rect,
                CornerRadius::ZERO,
                Stroke::new(1.0, CONTROL_BORDER),
                StrokeKind::Inside,
            );
            let cap = c.text_prop("Caption");
            let g = caption_text(ui, &cap, 12.0);
            // Caption sits on the top border.
            let pos = Pos2::new(rect.min.x + 6.0, rect.min.y);
            p.rect_filled(
                Rect::from_min_size(
                    pos - Vec2::new(0.0, g.size().y * 0.5),
                    g.size() + Vec2::splat(4.0),
                ),
                CornerRadius::ZERO,
                FORM_BG,
            );
            p.galley(pos, g, TEXT_COLOR);
        }
        ControlKind::Button => {
            p.rect_filled(
                rect,
                CornerRadius::same(3),
                CONTROL_BG.gamma_multiply(alpha as f32 / 255.0),
            );
            p.rect_stroke(
                rect,
                CornerRadius::same(3),
                Stroke::new(1.0, CONTROL_BORDER),
                StrokeKind::Inside,
            );
            // Subtle bottom edge for the raised look.
            p.line_segment(
                [
                    rect.left_bottom() + Vec2::new(3.0, -1.0),
                    rect.right_bottom() - Vec2::new(3.0, 1.0),
                ],
                Stroke::new(1.0, CONTROL_BORDER),
            );
            paint_centered(
                ui,
                rect.shrink2(Vec2::new(4.0, 2.0)),
                &c.text_prop("Caption"),
            );
        }
        ControlKind::Label => {
            paint_centered(
                ui,
                rect.shrink2(Vec2::new(2.0, 0.0)),
                &c.text_prop("Caption"),
            );
        }
        ControlKind::Edit | ControlKind::Memo => {
            p.rect_filled(rect, CornerRadius::ZERO, FIELD_BG);
            p.rect_stroke(
                rect,
                CornerRadius::ZERO,
                Stroke::new(1.0, CONTROL_BORDER),
                StrokeKind::Inside,
            );
            let text = c.text_prop("Text");
            let g = caption_text(ui, &text, 13.0);
            p.galley(rect.min + Vec2::new(4.0, 3.0), g, TEXT_COLOR);
        }
        ControlKind::CheckBox => {
            let box_rect = Rect::from_min_size(
                rect.min + Vec2::new(2.0, (rect.height() - 12.0) * 0.5),
                Vec2::splat(12.0),
            );
            p.rect_filled(box_rect, CornerRadius::same(2), FIELD_BG);
            p.rect_stroke(
                box_rect,
                CornerRadius::same(2),
                Stroke::new(1.0, CONTROL_BORDER),
                StrokeKind::Inside,
            );
            if c.bool_prop("Checked") {
                p.line_segment(
                    [box_rect.left_top() + Vec2::new(2.5, 6.0), box_rect.center()],
                    Stroke::new(2.0, Color32::from_rgb(0, 90, 200)),
                );
                p.line_segment(
                    [
                        box_rect.center(),
                        box_rect.right_bottom() - Vec2::new(2.5, 2.5),
                    ],
                    Stroke::new(2.0, Color32::from_rgb(0, 90, 200)),
                );
            }
            let g = caption_text(ui, &c.text_prop("Caption"), 13.0);
            p.galley(
                box_rect.right_center() + Vec2::new(5.0, -g.size().y * 0.5),
                g,
                TEXT_COLOR,
            );
        }
        ControlKind::RadioButton => {
            let center = rect.min + Vec2::new(8.0, rect.height() * 0.5);
            p.circle_filled(center, 6.0, FIELD_BG);
            p.circle_stroke(center, 6.0, Stroke::new(1.0, CONTROL_BORDER));
            if c.bool_prop("Checked") {
                p.circle_filled(center, 3.0, Color32::from_rgb(0, 90, 200));
            }
            let g = caption_text(ui, &c.text_prop("Caption"), 13.0);
            p.galley(center + Vec2::new(10.0, -g.size().y * 0.5), g, TEXT_COLOR);
        }
        ControlKind::ListBox | ControlKind::ComboBox => {
            p.rect_filled(rect, CornerRadius::ZERO, FIELD_BG);
            p.rect_stroke(
                rect,
                CornerRadius::ZERO,
                Stroke::new(1.0, CONTROL_BORDER),
                StrokeKind::Inside,
            );
            let items = c.text_prop("Items");
            let first = items.lines().next().unwrap_or("");
            let g = caption_text(ui, first, 13.0);
            p.galley(rect.min + Vec2::new(4.0, 3.0), g, TEXT_COLOR);
            if c.kind == ControlKind::ComboBox {
                // Dropdown arrow.
                let ax = rect.right() - 14.0;
                let ay = rect.center().y;
                p.line_segment(
                    [Pos2::new(ax - 4.0, ay - 2.0), Pos2::new(ax, ay + 2.0)],
                    Stroke::new(1.2, TEXT_COLOR),
                );
                p.line_segment(
                    [Pos2::new(ax, ay + 2.0), Pos2::new(ax + 4.0, ay - 2.0)],
                    Stroke::new(1.2, TEXT_COLOR),
                );
            }
        }
    }
}

/// The palette strip shown to the left of the canvas.
pub fn show_palette(ui: &mut egui::Ui, placing: &mut Option<ControlKind>) {
    egui::ScrollArea::vertical()
        .id_salt("palette")
        .show(ui, |ui| {
            ui.label(egui::RichText::new("Components").strong());
            ui.add_space(4.0);
            for kind in ControlKind::ALL {
                let selected = *placing == Some(kind);
                let label = kind.pascal_type();
                if ui
                    .selectable_label(selected, egui::RichText::new(label).monospace())
                    .clicked()
                {
                    *placing = if selected { None } else { Some(kind) };
                }
            }
            ui.add_space(8.0);
            ui.label(
                egui::RichText::new(
                    "Click a component,\nthen click the form\nto place it.\n\nEsc cancels.",
                )
                .small()
                .weak(),
            );
        });
}
