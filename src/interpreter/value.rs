//! Runtime values and scope for the Pascal interpreter

use anyhow::{Result, anyhow};
use std::collections::HashMap;

/// A Pascal exception that propagates through the interpreter
#[derive(Debug, Clone)]
pub struct PascalException {
    pub class_name: String,
    pub message: String,
}

impl std::fmt::Display for PascalException {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}: {}", self.class_name, self.message)
    }
}

impl std::error::Error for PascalException {}

/// Early return signal (for exit from functions/procedures)
#[derive(Debug, Clone)]
pub struct EarlyReturn {
    pub value: Option<Value>,
}

impl std::fmt::Display for EarlyReturn {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "EarlyReturn")
    }
}

impl std::error::Error for EarlyReturn {}

/// Runtime value
#[derive(Debug, Clone, PartialEq)]
pub enum Value {
    Integer(i64),
    Real(f64),
    Boolean(bool),
    Char(char),
    String(String),
    Nil,
    Object {
        class_name: String,
        fields: HashMap<String, Value>,
    },
    Array {
        elements: Vec<Value>,
        lower_bound: i64,
    },
    Record {
        fields: HashMap<String, Value>,
        /// Optional variant-record tag field name and active variant selector.
        variant_tag: Option<String>,
        /// Declared type name (for operator-overload dispatch and reflection).
        type_name: Option<String>,
    },
    Enum {
        type_name: String,
        ordinal: i64,
    },
    Set {
        elements: std::collections::HashSet<i64>,
    },
    /// Pointer into the interpreter heap (by id). `Value::Nil` represents a nil pointer.
    Pointer(usize),
    /// Anonymous function / lambda with its captured environment.
    Closure {
        params: Vec<(String, bool)>,
        body: crate::ast::Block,
        is_function: bool,
        return_type_name: String,
        captured: Vec<(String, Value)>,
    },
}

impl std::fmt::Display for Value {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Value::Integer(n) => write!(f, "{}", n),
            Value::Real(r) => write!(f, "{}", r),
            Value::Boolean(b) => write!(f, "{}", if *b { "TRUE" } else { "FALSE" }),
            Value::Char(c) => write!(f, "{}", c),
            Value::String(s) => write!(f, "{}", s),
            Value::Nil => write!(f, "nil"),
            Value::Object { class_name, .. } => write!(f, "<{}>", class_name),
            Value::Array { elements, .. } => {
                let items: Vec<String> = elements.iter().map(|v| format!("{}", v)).collect();
                write!(f, "({})", items.join(", "))
            }
            Value::Record { fields, .. } => {
                let items: Vec<String> = fields
                    .iter()
                    .map(|(k, v)| format!("{}: {}", k, v))
                    .collect();
                write!(f, "record({})", items.join("; "))
            }
            Value::Enum { type_name, ordinal } => {
                write!(f, "{}({})", type_name, ordinal)
            }
            Value::Set { elements } => {
                let mut items: Vec<String> = elements.iter().map(|n| n.to_string()).collect();
                items.sort();
                write!(f, "[{}]", items.join(", "))
            }
            Value::Pointer(id) => write!(f, "^{}", id),
            Value::Closure { .. } => write!(f, "<closure>"),
        }
    }
}

impl Value {
    pub(crate) fn as_integer(&self) -> Result<i64> {
        match self {
            Value::Integer(n) => Ok(*n),
            Value::Real(r) => Ok(*r as i64),
            Value::Boolean(b) => Ok(if *b { 1 } else { 0 }),
            Value::Enum { ordinal, .. } => Ok(*ordinal),
            Value::Char(c) => Ok(*c as i64),
            _ => Err(anyhow!("Cannot convert {:?} to integer", self)),
        }
    }

    pub(crate) fn as_real(&self) -> Result<f64> {
        match self {
            Value::Integer(n) => Ok(*n as f64),
            Value::Real(r) => Ok(*r),
            _ => Err(anyhow!("Cannot convert {:?} to real", self)),
        }
    }

    pub(crate) fn as_boolean(&self) -> Result<bool> {
        match self {
            Value::Boolean(b) => Ok(*b),
            Value::Integer(n) => Ok(*n != 0),
            _ => Err(anyhow!("Cannot convert {:?} to boolean", self)),
        }
    }
}

/// Case-insensitive identifier key for scope/field maps.
///
/// Pascal identifiers are case-insensitive; scope maps store lowercased
/// keys. `lower_key` avoids a heap allocation whenever the name is already
/// lowercase ASCII (the common case on hot paths) — map lookups take `&str`,
/// so the borrowed form needs no allocation at all. Non-ASCII or mixed-case
/// names fall back to the fully Unicode-aware `to_lowercase`.
pub(crate) fn lower_key(name: &str) -> std::borrow::Cow<'_, str> {
    if name
        .bytes()
        .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'_')
    {
        std::borrow::Cow::Borrowed(name)
    } else {
        std::borrow::Cow::Owned(name.to_lowercase())
    }
}

/// FxHash-style hasher for interpreter maps.
///
/// Scope/function lookups hash short identifier strings millions of times
/// per run; SipHash's collision resistance is wasted on non-adversarial
/// keys. This is the same trade-off `rustc-hash` makes, implemented locally
/// to keep the dependency footprint at zero.
#[derive(Default)]
pub(crate) struct FastHasher {
    hash: u64,
}

const FAST_HASH_SEED: u64 = 0x51_7c_c1_b7_27_22_0a_95;

impl FastHasher {
    #[inline]
    fn add(&mut self, word: u64) {
        self.hash = (self.hash.rotate_left(5) ^ word).wrapping_mul(FAST_HASH_SEED);
    }
}

impl std::hash::Hasher for FastHasher {
    #[inline]
    fn finish(&self) -> u64 {
        self.hash
    }

    #[inline]
    fn write(&mut self, bytes: &[u8]) {
        let (chunks, rem) = bytes.as_chunks::<8>();
        for chunk in chunks {
            self.add(u64::from_le_bytes(*chunk));
        }
        if !rem.is_empty() {
            let mut buf = [0u8; 8];
            buf[..rem.len()].copy_from_slice(rem);
            self.add(u64::from_le_bytes(buf));
        }
    }

    #[inline]
    fn write_u8(&mut self, n: u8) {
        self.add(n as u64);
    }

    #[inline]
    fn write_u32(&mut self, n: u32) {
        self.add(n as u64);
    }

    #[inline]
    fn write_u64(&mut self, n: u64) {
        self.add(n);
    }

    #[inline]
    fn write_usize(&mut self, n: usize) {
        self.add(n as u64);
    }
}

/// `BuildHasher` pairing for [`FastHasher`].
pub(crate) type FastBuildHasher = std::hash::BuildHasherDefault<FastHasher>;

/// Variable scope
#[derive(Debug, Clone)]

pub struct Scope {
    variables: HashMap<String, Value, FastBuildHasher>,
    /// Number of `Value::Closure` bindings in this scope. Lets the runtime
    /// skip the per-call closure probe in `call_function` when no closures
    /// exist anywhere (the common case).
    closure_count: usize,
}

impl Scope {
    pub(crate) fn new() -> Self {
        Self {
            variables: HashMap::default(),
            closure_count: 0,
        }
    }

    /// Drop all bindings while keeping the table's allocated capacity, so a
    /// pooled/reused scope does not pay for rehashing on the next call.
    pub(crate) fn clear(&mut self) {
        self.variables.clear();
        self.closure_count = 0;
    }

    /// Get a variable value by *already-lowercased* key (hot path — callers
    /// normalize once via [`lower_key`] before walking the scope chain).
    pub fn get(&self, name: &str) -> Option<&Value> {
        self.variables.get(name)
    }

    /// Insert a binding. Maintains `closure_count` for the closure
    /// fast-path probe.
    pub(crate) fn insert(&mut self, name: String, value: Value) {
        let new_closure = matches!(value, Value::Closure { .. });
        if let Some(old) = self.variables.insert(name, value) {
            self.closure_count -= matches!(old, Value::Closure { .. }) as usize;
        }
        self.closure_count += new_closure as usize;
    }

    /// Single-probe set: replaces in place when the binding exists (no key
    /// allocation), inserts otherwise. `key` must already be lowercased.
    pub(crate) fn set(&mut self, key: std::borrow::Cow<'_, str>, value: Value) {
        if let Some(slot) = self.variables.get_mut(key.as_ref()) {
            let old_closure = matches!(slot, Value::Closure { .. });
            let new_closure = matches!(value, Value::Closure { .. });
            *slot = value;
            self.closure_count = self.closure_count + new_closure as usize - old_closure as usize;
        } else {
            self.insert(key.into_owned(), value);
        }
    }

    /// True when this scope holds at least one closure binding.
    pub(crate) fn has_closures(&self) -> bool {
        self.closure_count > 0
    }

    /// Get a variable mutably by *already-lowercased* key.
    pub(crate) fn get_mut(&mut self, name: &str) -> Option<&mut Value> {
        self.variables.get_mut(name)
    }

    /// Membership check by *already-lowercased* key.
    pub(crate) fn contains_key(&self, name: &str) -> bool {
        self.variables.contains_key(name)
    }

    pub(crate) fn iter(&self) -> impl Iterator<Item = (&String, &Value)> {
        self.variables.iter()
    }
}
