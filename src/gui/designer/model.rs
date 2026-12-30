//! Form designer data model: components, property specs, and the form file
//! format (`<name>.form.json` stored next to the `.pas` source).

use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

/// Visual control kinds offered by the palette, Delphi-style `T`-prefixed.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Serialize, Deserialize)]
pub enum ControlKind {
    Button,
    Label,
    Edit,
    Memo,
    Panel,
    GroupBox,
    CheckBox,
    RadioButton,
    ListBox,
    ComboBox,
}

impl ControlKind {
    /// All kinds in palette order.
    pub const ALL: [ControlKind; 10] = [
        ControlKind::Button,
        ControlKind::Label,
        ControlKind::Edit,
        ControlKind::Memo,
        ControlKind::Panel,
        ControlKind::GroupBox,
        ControlKind::CheckBox,
        ControlKind::RadioButton,
        ControlKind::ListBox,
        ControlKind::ComboBox,
    ];

    /// Delphi-style class name used in generated code.
    pub fn pascal_type(self) -> &'static str {
        match self {
            ControlKind::Button => "TButton",
            ControlKind::Label => "TLabel",
            ControlKind::Edit => "TEdit",
            ControlKind::Memo => "TMemo",
            ControlKind::Panel => "TPanel",
            ControlKind::GroupBox => "TGroupBox",
            ControlKind::CheckBox => "TCheckBox",
            ControlKind::RadioButton => "TRadioButton",
            ControlKind::ListBox => "TListBox",
            ControlKind::ComboBox => "TComboBox",
        }
    }

    /// Inverse of [`ControlKind::pascal_type`] — used when reading `.dfm`.
    pub fn from_dfm_type(type_name: &str) -> Option<ControlKind> {
        ControlKind::ALL
            .into_iter()
            .find(|k| k.pascal_type() == type_name)
    }

    /// Default design-time size in pixels.
    pub fn default_size(self) -> (i32, i32) {
        match self {
            ControlKind::Button => (90, 28),
            ControlKind::Label => (100, 20),
            ControlKind::Edit => (120, 24),
            ControlKind::Memo => (160, 90),
            ControlKind::Panel => (160, 100),
            ControlKind::GroupBox => (160, 110),
            ControlKind::CheckBox => (110, 22),
            ControlKind::RadioButton => (110, 22),
            ControlKind::ListBox => (140, 90),
            ControlKind::ComboBox => (140, 26),
        }
    }

    /// Event names this control kind supports (beyond the common `OnClick`).
    pub fn events(self) -> &'static [&'static str] {
        match self {
            ControlKind::Edit
            | ControlKind::Memo
            | ControlKind::ListBox
            | ControlKind::ComboBox => &["OnClick", "OnChange", "OnKeyPress"],
            ControlKind::CheckBox | ControlKind::RadioButton => &["OnClick", "OnChange"],
            _ => &["OnClick"],
        }
    }
}

/// How a property value is edited in the Object Inspector.
#[derive(Clone, Copy, Debug)]
pub enum PropKind {
    Text,
    Int,
    Bool,
    Color,
    Enum(&'static [&'static str]),
}

/// A single editable property.
#[derive(Clone, Debug)]
pub struct PropSpec {
    pub name: &'static str,
    pub kind: PropKind,
    pub default: PropValue,
}

/// Serializable property value.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum PropValue {
    Text(String),
    Int(i32),
    Bool(bool),
    Color(String),
}

impl PropValue {
    pub fn as_int(&self) -> i32 {
        match self {
            PropValue::Int(v) => *v,
            PropValue::Text(s) => s.parse().unwrap_or(0),
            PropValue::Bool(b) => *b as i32,
            PropValue::Color(_) => 0,
        }
    }

    pub fn as_bool(&self) -> bool {
        match self {
            PropValue::Bool(b) => *b,
            PropValue::Int(v) => *v != 0,
            PropValue::Text(s) => s.eq_ignore_ascii_case("true"),
            PropValue::Color(_) => false,
        }
    }

    /// Owned string form, used by codegen and the inspector.
    pub fn to_text(&self) -> String {
        match self {
            PropValue::Text(s) | PropValue::Color(s) => s.clone(),
            PropValue::Int(v) => v.to_string(),
            PropValue::Bool(b) => b.to_string(),
        }
    }
}

/// Geometry + behavior properties shared by every control.
const COMMON_PROPS: &[PropSpec] = &[
    PropSpec {
        name: "Left",
        kind: PropKind::Int,
        default: PropValue::Int(0),
    },
    PropSpec {
        name: "Top",
        kind: PropKind::Int,
        default: PropValue::Int(0),
    },
    PropSpec {
        name: "Width",
        kind: PropKind::Int,
        default: PropValue::Int(100),
    },
    PropSpec {
        name: "Height",
        kind: PropKind::Int,
        default: PropValue::Int(30),
    },
    PropSpec {
        name: "Enabled",
        kind: PropKind::Bool,
        default: PropValue::Bool(true),
    },
    PropSpec {
        name: "Visible",
        kind: PropKind::Bool,
        default: PropValue::Bool(true),
    },
];

fn spec(name: &'static str, kind: PropKind, default: PropValue) -> PropSpec {
    PropSpec {
        name,
        kind,
        default,
    }
}

/// Property specs for a control kind (common props first, then kind-specific).
pub fn props_for(kind: ControlKind) -> Vec<PropSpec> {
    let mut v: Vec<PropSpec> = COMMON_PROPS.to_vec();
    match kind {
        ControlKind::Button => v.push(spec(
            "Caption",
            PropKind::Text,
            PropValue::Text("Button".into()),
        )),
        ControlKind::Label => v.push(spec(
            "Caption",
            PropKind::Text,
            PropValue::Text("Label".into()),
        )),
        ControlKind::Edit => {
            v.push(spec("Text", PropKind::Text, PropValue::Text(String::new())));
            v.push(spec("ReadOnly", PropKind::Bool, PropValue::Bool(false)));
            v.push(spec("MaxLength", PropKind::Int, PropValue::Int(0)));
        }
        ControlKind::Memo => {
            v.push(spec("Text", PropKind::Text, PropValue::Text(String::new())));
            v.push(spec("ReadOnly", PropKind::Bool, PropValue::Bool(false)));
            v.push(spec("WordWrap", PropKind::Bool, PropValue::Bool(true)));
        }
        ControlKind::Panel => {
            v.push(spec(
                "Color",
                PropKind::Color,
                PropValue::Color("#d4d0c8".into()),
            ));
        }
        ControlKind::GroupBox => v.push(spec(
            "Caption",
            PropKind::Text,
            PropValue::Text("Group".into()),
        )),
        ControlKind::CheckBox => {
            v.push(spec(
                "Caption",
                PropKind::Text,
                PropValue::Text("CheckBox".into()),
            ));
            v.push(spec("Checked", PropKind::Bool, PropValue::Bool(false)));
        }
        ControlKind::RadioButton => {
            v.push(spec(
                "Caption",
                PropKind::Text,
                PropValue::Text("RadioButton".into()),
            ));
            v.push(spec("Checked", PropKind::Bool, PropValue::Bool(false)));
        }
        ControlKind::ListBox => v.push(spec(
            "Items",
            PropKind::Text,
            PropValue::Text("Item1\nItem2\nItem3".into()),
        )),
        ControlKind::ComboBox => {
            v.push(spec(
                "Items",
                PropKind::Text,
                PropValue::Text("Item1\nItem2\nItem3".into()),
            ));
            v.push(spec(
                "Style",
                PropKind::Enum(&["csDropDown", "csDropDownList"]),
                PropValue::Text("csDropDown".into()),
            ));
        }
    }
    v
}

/// A single placed control on the form.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Control {
    /// Component name, e.g. `Button1` — must be a valid Pascal identifier.
    pub name: String,
    pub kind: ControlKind,
    /// Property values keyed by spec name; missing keys use the spec default.
    pub props: BTreeMap<String, PropValue>,
    /// Event name -> handler identifier, e.g. `"OnClick" -> "Button1Click"`.
    pub events: BTreeMap<String, String>,
}

impl Control {
    pub fn new(name: String, kind: ControlKind, left: i32, top: i32) -> Control {
        let mut props = BTreeMap::new();
        for spec in props_for(kind) {
            let mut value = spec.default.clone();
            match spec.name {
                "Left" => value = PropValue::Int(left),
                "Top" => value = PropValue::Int(top),
                "Width" => value = PropValue::Int(kind.default_size().0),
                "Height" => value = PropValue::Int(kind.default_size().1),
                _ => {}
            }
            props.insert(spec.name.to_string(), value);
        }
        Control {
            name,
            kind,
            props,
            events: BTreeMap::new(),
        }
    }

    /// Look up a property, falling back to the kind's spec default.
    pub fn prop(&self, name: &str) -> PropValue {
        if let Some(v) = self.props.get(name) {
            return v.clone();
        }
        props_for(self.kind)
            .into_iter()
            .find(|s| s.name == name)
            .map(|s| s.default)
            .unwrap_or(PropValue::Text(String::new()))
    }

    pub fn set_prop(&mut self, name: &str, value: PropValue) {
        self.props.insert(name.to_string(), value);
    }

    pub fn int_prop(&self, name: &str) -> i32 {
        self.prop(name).as_int()
    }

    pub fn bool_prop(&self, name: &str) -> bool {
        self.prop(name).as_bool()
    }

    pub fn text_prop(&self, name: &str) -> String {
        self.prop(name).to_text()
    }

    pub fn left(&self) -> i32 {
        self.int_prop("Left")
    }
    pub fn top(&self) -> i32 {
        self.int_prop("Top")
    }
    pub fn width(&self) -> i32 {
        self.int_prop("Width")
    }
    pub fn height(&self) -> i32 {
        self.int_prop("Height")
    }

    /// Caption shown on buttons/labels/groups; falls back per kind.
    pub fn caption(&self) -> String {
        match self.kind {
            ControlKind::Edit | ControlKind::Memo => self.text_prop("Text"),
            ControlKind::ListBox | ControlKind::ComboBox => self.name.clone(),
            _ => self.text_prop("Caption"),
        }
    }
}

/// A designed form: size plus an ordered list of controls (z-order = vec order).
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct FormModel {
    pub name: String,
    pub width: i32,
    pub height: i32,
    pub controls: Vec<Control>,
}

impl FormModel {
    pub fn new(name: impl Into<String>) -> FormModel {
        FormModel {
            name: name.into(),
            width: 480,
            height: 320,
            controls: Vec::new(),
        }
    }

    /// Path of the sidecar file for a `.pas` source: `<stem>.form.json`.
    pub fn sidecar_path(pas_path: &Path) -> PathBuf {
        pas_path.with_file_name(format!(
            "{}.form.json",
            pas_path
                .file_stem()
                .and_then(|s| s.to_str())
                .unwrap_or("Form")
        ))
    }

    pub fn load(pas_path: &Path) -> Option<FormModel> {
        let path = Self::sidecar_path(pas_path);
        let text = std::fs::read_to_string(path).ok()?;
        serde_json::from_str(&text).ok()
    }

    pub fn save(&self, pas_path: &Path) -> std::io::Result<()> {
        let path = Self::sidecar_path(pas_path);
        let text = serde_json::to_string_pretty(self).map_err(std::io::Error::other)?;
        std::fs::write(path, text)
    }

    /// Add a control, cascading its position so new components don't overlap.
    pub fn add_control(&mut self, kind: ControlKind) -> usize {
        let index = self.controls.len();
        let n = index as i32;
        let left = 24 + (n * 20) % 200;
        let top = 24 + (n * 20) % 160;
        let name = self.unique_name(kind);
        self.controls.push(Control::new(name, kind, left, top));
        index
    }

    /// Add a control at an explicit canvas position (palette click-to-place).
    pub fn add_control_at(&mut self, kind: ControlKind, left: i32, top: i32) -> usize {
        let index = self.controls.len();
        let name = self.unique_name(kind);
        self.controls.push(Control::new(name, kind, left, top));
        index
    }

    fn unique_name(&self, kind: ControlKind) -> String {
        let prefix = kind.pascal_type().trim_start_matches('T');
        let mut n = self.controls.len() + 1;
        loop {
            let candidate = format!("{}{}", prefix, n);
            if !self.controls.iter().any(|c| c.name == candidate) {
                return candidate;
            }
            n += 1;
        }
    }

    pub fn remove_control(&mut self, index: usize) {
        if index < self.controls.len() {
            self.controls.remove(index);
        }
    }

    /// Rename a control, keeping names unique.
    pub fn rename_control(&mut self, index: usize, new_name: String) {
        if index >= self.controls.len() {
            return;
        }
        let sanitized: String = new_name
            .chars()
            .filter(|c| c.is_alphanumeric() || *c == '_')
            .collect();
        if sanitized.is_empty() {
            return;
        }
        if self
            .controls
            .iter()
            .enumerate()
            .any(|(i, c)| i != index && c.name == sanitized)
        {
            return;
        }
        self.controls[index].name = sanitized;
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn new_form_has_default_size() {
        let form = FormModel::new("Form1");
        assert_eq!(form.width, 480);
        assert_eq!(form.height, 320);
        assert!(form.controls.is_empty());
    }

    #[test]
    fn add_control_assigns_unique_names() {
        let mut form = FormModel::new("Form1");
        form.add_control(ControlKind::Button);
        form.add_control(ControlKind::Button);
        form.add_control(ControlKind::Edit);
        assert_eq!(form.controls[0].name, "Button1");
        assert_eq!(form.controls[1].name, "Button2");
        assert_eq!(form.controls[2].name, "Edit3");
    }

    #[test]
    fn add_control_at_uses_given_position() {
        let mut form = FormModel::new("Form1");
        form.add_control_at(ControlKind::Label, 100, 50);
        assert_eq!(form.controls[0].left(), 100);
        assert_eq!(form.controls[0].top(), 50);
        assert_eq!(form.controls[0].width(), 100);
        assert_eq!(form.controls[0].height(), 20);
    }

    #[test]
    fn remove_control_shifts_indices() {
        let mut form = FormModel::new("Form1");
        form.add_control(ControlKind::Button);
        form.add_control(ControlKind::Label);
        form.remove_control(0);
        assert_eq!(form.controls.len(), 1);
        assert_eq!(form.controls[0].name, "Label2");
    }

    #[test]
    fn rename_control_rejects_duplicates_and_empty() {
        let mut form = FormModel::new("Form1");
        form.add_control(ControlKind::Button);
        form.add_control(ControlKind::Edit);
        form.rename_control(1, "Button1".to_string());
        assert_eq!(form.controls[1].name, "Edit2");
        form.rename_control(1, "!!!".to_string());
        assert_eq!(form.controls[1].name, "Edit2");
        form.rename_control(1, "MyEdit".to_string());
        assert_eq!(form.controls[1].name, "MyEdit");
    }

    #[test]
    fn props_fall_back_to_defaults() {
        let c = Control::new("Button1".into(), ControlKind::Button, 10, 20);
        assert_eq!(c.left(), 10);
        assert_eq!(c.top(), 20);
        assert_eq!(c.width(), 90);
        assert_eq!(c.caption(), "Button");
        assert!(c.bool_prop("Enabled"));
        assert!(c.bool_prop("Visible"));
    }

    #[test]
    fn form_json_roundtrip() {
        let mut form = FormModel::new("Form1");
        form.add_control(ControlKind::Button);
        form.controls[0].set_prop("Caption", PropValue::Text("OK".into()));
        form.controls[0]
            .events
            .insert("OnClick".into(), "Button1Click".into());
        let json = serde_json::to_string(&form).unwrap();
        let back: FormModel = serde_json::from_str(&json).unwrap();
        assert_eq!(back.controls[0].name, "Button1");
        assert_eq!(back.controls[0].text_prop("Caption"), "OK");
        assert_eq!(
            back.controls[0].events.get("OnClick").unwrap(),
            "Button1Click"
        );
    }
}
