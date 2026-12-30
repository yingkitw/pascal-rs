//! Property-based test: the `.dfm` writer and parser are exact inverses.
//!
//! Random `FormModel`s are generated (valid Pascal identifiers, typed property
//! values, events), serialized with `generate_dfm`, and must parse back into
//! an equal model via `parse_dfm`.
//!
//! Runs only with `--features gui` (the designer is feature-gated):
//! `cargo test --features gui --test proptest_dfm`

#![cfg(feature = "gui")]

use pascal::gui::designer::{
    Control, ControlKind, FormModel, PropKind, PropValue, generate_dfm, parse_dfm, props_for,
};
use proptest::prelude::*;

/// Characters allowed in generated text values. Excludes `.dfm` structural
/// characters (`=`, `|`, newlines); single quotes are included on purpose —
/// they exercise the `''` escaping.
const TEXT_ALPHABET: &[u8] = b"abcdefg XYZ 0123 '_:.,()+/-";

/// Deterministic pseudo-text from a seed (so proptest shrinking stays meaningful).
fn pseudo_text(seed: u16, salt: usize) -> String {
    let n = (seed as usize % 8) + 1;
    (0..n)
        .map(|j| {
            let idx =
                (seed as usize * (j + salt + 3) * 31 + j * 17 + salt * 7) % TEXT_ALPHABET.len();
            TEXT_ALPHABET[idx] as char
        })
        .collect()
}

/// Deterministic multi-line list value for `Items` (no `|`, no empty lines).
fn pseudo_items(seed: u16, salt: usize) -> String {
    let lines = (seed as usize % 4) + 1;
    (0..lines)
        .map(|i| pseudo_text(seed ^ (i as u16 * 977), salt + i))
        .collect::<Vec<_>>()
        .join("\n")
}

/// Fill every spec property of a control with a deterministic seeded value.
fn fill_props(control: &mut Control, seed: u16) {
    for (i, spec) in props_for(control.kind).into_iter().enumerate() {
        let value = match spec.kind {
            PropKind::Int => PropValue::Int(((seed as i32 + i as i32 * 7) % 4001) - 100),
            PropKind::Bool => PropValue::Bool((seed >> (i % 16)) & 1 == 1),
            PropKind::Color => PropValue::Color(format!(
                "#{:06x}",
                // wrapping ops: `seed as u32 * 2654435761` overflows u32 for
                // seed >= 2 (u32::MAX / 2654435761 ~= 1.6) and panics in debug
                // builds; the scramble is deterministic either way.
                (seed as u32)
                    .wrapping_mul(2654435761)
                    .wrapping_add((i as u32).wrapping_mul(40503))
                    & 0xFFFFFF
            )),
            PropKind::Text => PropValue::Text(if spec.name == "Items" {
                pseudo_items(seed, i)
            } else {
                pseudo_text(seed, i)
            }),
            PropKind::Enum(list) => {
                PropValue::Text(list[(seed as usize + i) % list.len()].to_string())
            }
        };
        control.set_prop(spec.name, value);
    }
}

/// Unique component name for the i-th placed control.
fn component_name(kind: ControlKind, index: usize) -> String {
    format!(
        "{}{}",
        kind.pascal_type().trim_start_matches('T'),
        index + 1
    )
}

fn arb_form() -> impl Strategy<Value = FormModel> {
    (
        r"[A-Za-z][A-Za-z0-9_]{0,11}",
        100i32..=2000,
        100i32..=2000,
        proptest::collection::vec(
            (
                proptest::sample::select(ControlKind::ALL.to_vec()),
                any::<u16>(),
            ),
            0..=6,
        ),
    )
        .prop_map(|(name, width, height, kinds_and_seeds)| {
            let mut form = FormModel::new(name);
            form.width = width;
            form.height = height;
            for (i, (kind, seed)) in kinds_and_seeds.into_iter().enumerate() {
                let mut control = Control::new(component_name(kind, i), kind, 0, 0);
                fill_props(&mut control, seed);
                // Attach events for even (control, event) pairs, deterministic.
                for (ev_i, event) in kind.events().iter().enumerate() {
                    if (i + ev_i) % 2 == 0 {
                        control.events.insert(
                            event.to_string(),
                            format!("{}Click", kind.pascal_type().trim_start_matches('T')),
                        );
                    }
                }
                form.controls.push(control);
            }
            form
        })
}

proptest! {
    #[test]
    fn dfm_write_then_parse_is_identity(form in arb_form()) {
        let text = generate_dfm(&form);
        let back = parse_dfm(&text).unwrap_or_else(|e| {
            panic!("parse of generated .dfm failed: {e}\n--- .dfm ---\n{text}")
        });
        prop_assert_eq!(back, form);
    }
}
