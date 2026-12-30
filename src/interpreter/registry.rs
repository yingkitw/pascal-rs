//! Scope/heap/variable access and declaration registration (Interpreter impl).

use super::*;

impl Interpreter {
    /// Allocate a new heap slot initialized to `value`, returning its pointer id.
    pub(super) fn heap_alloc(&mut self, value: Value) -> usize {
        let id = self.next_heap_id;
        self.next_heap_id += 1;
        self.heap.insert(id, value);
        id
    }

    /// Read a variable, supporting dotted record/object field access (e.g. `a.b.c`)
    /// and parameterless method calls (e.g. `obj.Current`).
    /// Read a variable, supporting dotted record/object field access (e.g. `a.b.c`)
    /// and parameterless method calls (e.g. `obj.Current`).
    pub(super) fn eval_variable(&mut self, name: &str) -> Result<Value> {
        if let Some((recv, member)) = name.rsplit_once('.') {
            let recv_val = match self.eval_variable(recv) {
                Ok(v) => v,
                Err(e) => {
                    // `ClassName.Constructor` used as a value (no argument list).
                    if let Some(class) = self.find_class(recv) {
                        let class_name = class.name.clone();
                        let (decl_class, method) =
                            self.find_method_ctx(&class_name, member).ok_or_else(|| {
                                anyhow::anyhow!("Class '{}' has no member '{}'", class_name, member)
                            })?;
                        if method.is_constructor {
                            return self.instantiate_class(&class_name, &method, &[], &decl_class);
                        }
                        return Err(anyhow::anyhow!(
                            "Class method '{}' on '{}' requires an instance",
                            member,
                            recv
                        ));
                    }
                    return Err(e);
                }
            };
            // `obj.Member` with no argument list: dispatch properties and
            // parameterless methods when `member` is not a field.
            if let Value::Object {
                class_name, fields, ..
            } = &recv_val
                && !fields.contains_key(&member.to_lowercase())
            {
                let class_name = class_name.clone();
                if let Some((_, prop)) = self.find_property_ctx(&class_name, member) {
                    return self.read_property(&recv_val, &class_name, &prop, &[], Some(recv));
                }
                if let Some((decl_class, method)) = self.find_method_ctx(&class_name, member)
                    && method.block.is_some()
                {
                    let (result, _) = self.invoke_method(
                        recv_val.clone(),
                        &method,
                        &[],
                        Some(recv),
                        &decl_class,
                    )?;
                    return Ok(result);
                }
            }
            // Record member with no argument list: dispatch parameterless
            // record methods when `member` is not a field (Delphi advanced
            // records — `S := P.Sum;` parses as a Variable, not a call).
            if let Value::Record {
                type_name: Some(rec_type),
                fields,
                ..
            } = &recv_val
                && !fields.contains_key(&member.to_lowercase())
                && self.find_record_method(rec_type, member).is_some()
            {
                let rec_type = rec_type.clone();
                return self.invoke_record_method(
                    &rec_type,
                    member,
                    recv_val.clone(),
                    &[],
                    Some(recv.to_string()),
                );
            }
            return Ok(Self::read_field_path(&recv_val, member));
        }
        if let Some(val) = self.runtime.get_variable_value(name) {
            return Ok(val);
        }
        if name.eq_ignore_ascii_case("self") {
            return self
                .method_self
                .last()
                .cloned()
                .ok_or_else(|| anyhow::anyhow!("'self' used outside a method body"));
        }
        // Unqualified field read inside a method body.
        if let Some(Value::Object { fields, .. } | Value::Record { fields, .. }) =
            self.method_self.last()
            && let Some(v) = fields.get(&name.to_lowercase())
        {
            return Ok(v.clone());
        }
        // Unqualified parameterless method call inside a method body (implicit self).
        if let Some(recv) = self.method_self.last().cloned() {
            match recv {
                Value::Object { class_name, .. } => {
                    let class_name = class_name.clone();
                    if let Some((decl_class, method)) = self.find_method_ctx(&class_name, name)
                        && method.block.is_some()
                    {
                        let obj = self.method_self.last().cloned().unwrap_or(Value::Nil);
                        let (result, _) =
                            self.invoke_method(obj, &method, &[], Some("self"), &decl_class)?;
                        return Ok(result);
                    }
                }
                Value::Record {
                    type_name: Some(ref rec_type),
                    ..
                } => {
                    let rec_type = rec_type.clone();
                    if self.find_record_method(&rec_type, name).is_some() {
                        return self.invoke_record_method(
                            &rec_type,
                            name,
                            recv,
                            &[],
                            Some("self".to_string()),
                        );
                    }
                }
                _ => {}
            }
        }
        Err(anyhow::anyhow!("Undefined variable: {}", name))
    }

    /// Walk a dotted field path under a record/object value.
    /// Walk a dotted field path under a record/object value.
    pub(super) fn read_field_path(value: &Value, path: &str) -> Value {
        let mut current = value.clone();
        for part in path.split('.') {
            current = match &current {
                Value::Record { fields, .. } | Value::Object { fields, .. } => fields
                    .get(&part.to_lowercase())
                    .cloned()
                    .unwrap_or(Value::Nil),
                _ => Value::Nil,
            };
        }
        current
    }

    /// Assign to a variable or a dotted record/object field path (e.g. `a.b := ...`).
    /// Assign to a variable or a dotted record/object field path (e.g. `a.b := ...`).
    pub(super) fn assign_variable(&mut self, name: &str, value: Value) -> Result<()> {
        // Property write: `obj.Prop := v` where `Prop` declares a write accessor.
        if let Some((recv, member)) = name.rsplit_once('.')
            && let Ok(recv_val) = self.eval_variable(recv)
            && let Value::Object { class_name, .. } = &recv_val
        {
            let class_name = class_name.clone();
            if let Some((_, prop)) = self.find_property_ctx(&class_name, member) {
                return self.write_property(&recv_val, &class_name, &prop, &[], value, Some(recv));
            }
        }
        if let Some((base, rest)) = name.split_once('.') {
            if base.eq_ignore_ascii_case("self") {
                if let Some(obj) = self.method_self.last_mut() {
                    Self::write_field_path(obj, rest, value);
                    return Ok(());
                }
                return Err(anyhow::anyhow!("'self' used outside a method body"));
            }
            let mut base_val = match self.runtime.get_variable_value(base) {
                Some(v) => v,
                None => {
                    // Inside a method body, `Field.Sub := v` writes through to
                    // the receiver object (mirrors the unqualified field write
                    // below; reads resolve the same way in `eval_variable`).
                    let receiver_has_base = matches!(
                        self.method_self.last(),
                        Some(Value::Object { fields, .. })
                            if fields.contains_key(&base.to_lowercase())
                    );
                    if !receiver_has_base {
                        return Err(anyhow::anyhow!("Undefined variable: {}", base));
                    }
                    // Drill the FULL dotted name (`base.rest`) from the
                    // receiver so `b.Caption := v` writes b's field, not a new
                    // top-level field on the receiver.
                    let mut recv = self.method_self.last().cloned().unwrap();
                    Self::write_field_path(&mut recv, name, value);
                    if let Some(slot) = self.method_self.last_mut() {
                        *slot = recv;
                    }
                    return Ok(());
                }
            };
            Self::write_field_path(&mut base_val, rest, value);
            self.runtime.set_variable(base, base_val);
            return Ok(());
        }
        if name.eq_ignore_ascii_case("self") {
            if let Some(slot) = self.method_self.last_mut() {
                *slot = value;
                return Ok(());
            }
            return Err(anyhow::anyhow!("'self' used outside a method body"));
        }
        // Inside a method body, an unqualified name that is not a local/param
        // but is a declared field writes through to the receiver object/record.
        if !self.runtime.has_variable(name)
            && let Some(Value::Object { fields, .. } | Value::Record { fields, .. }) =
                self.method_self.last_mut()
            && fields.contains_key(&name.to_lowercase())
        {
            fields.insert(name.to_lowercase(), value);
            return Ok(());
        }
        self.runtime.set_variable(name, value);
        Ok(())
    }
    pub(super) fn write_field_path(root: &mut Value, path: &str, value: Value) {
        let mut segments: Vec<&str> = path.split('.').collect();
        fn drill(val: &mut Value, segs: &mut Vec<&str>, value: Value) {
            if segs.is_empty() {
                return;
            }
            let seg = segs.remove(0).to_lowercase();
            if segs.is_empty() {
                match val {
                    Value::Record { fields, .. } | Value::Object { fields, .. } => {
                        fields.insert(seg, value);
                    }
                    _ => {}
                }
                return;
            }
            match val {
                Value::Record { fields, .. } | Value::Object { fields, .. } => {
                    if let Some(child) = fields.get_mut(&seg) {
                        drill(child, segs, value);
                    }
                }
                _ => {}
            }
        }
        drill(root, &mut segments, value);
    }

    /// Get the current scope for testing purposes
    /// Load uses clause units (simplified implementation)
    pub fn load_uses_clause(&mut self, uses: &[String]) -> Result<()> {
        for unit_name in uses {
            match unit_name.to_lowercase().as_str() {
                // Built-in stub units — resolved by BuiltinRegistry, no file needed.
                "sysutils" | "classes" => {
                    if self.runtime.is_verbose() {
                        eprintln!("[interpreter] Loading unit: {}", unit_name);
                    }
                }
                _ => self.load_user_unit(unit_name)?,
            }
        }
        Ok(())
    }

    /// Load a user unit by name: a cached `.ppu` at least as new as its source
    /// is consumed (`ModuleLoader::load_from_ppu`), otherwise the unit source
    /// is located and parsed. The unit's implementation declarations carry the
    /// bodies for every interface-declared routine (Pascal requires one
    /// implementation per interface declaration), so they are registered
    /// through the same block-registration path a program uses. Recursive
    /// `uses` clauses are loaded with `loaded_units` as the cycle guard /
    /// duplicate-load protection (each unit loads at most once per run).
    fn load_user_unit(&mut self, unit_name: &str) -> Result<()> {
        let key = unit_name.to_lowercase();
        if self.loaded_units.contains(&key) {
            return Ok(());
        }
        self.loaded_units.insert(key);
        if self.runtime.is_verbose() {
            eprintln!("[interpreter] Loading unit: {}", unit_name);
        }

        let unit = match self.loader.find_ppu_file(unit_name) {
            Ok(ppu_path) if self.ppu_is_fresh(&ppu_path, unit_name) => self
                .loader
                .load_from_ppu(unit_name)
                .map_err(|e| anyhow::anyhow!("Loading cached unit '{}': {:?}", unit_name, e))?,
            _ => self.load_unit_from_source(unit_name)?,
        };

        let mut all_uses = unit.uses.clone();
        all_uses.extend(unit.interface.uses.iter().cloned());
        all_uses.extend(unit.implementation.uses.iter().cloned());
        self.load_uses_clause(&all_uses)?;

        let block = Block {
            consts: unit
                .interface
                .constants
                .iter()
                .chain(unit.implementation.constants.iter())
                .cloned()
                .collect(),
            types: unit
                .interface
                .types
                .iter()
                .chain(unit.implementation.types.iter())
                .cloned()
                .collect(),
            vars: unit
                .interface
                .variables
                .iter()
                .chain(unit.implementation.variables.iter())
                .cloned()
                .collect(),
            procedures: unit.implementation.procedures.clone(),
            functions: unit.implementation.functions.clone(),
            classes: unit
                .interface
                .classes
                .iter()
                .chain(unit.implementation.classes.iter())
                .cloned()
                .collect(),
            interfaces: unit.interface.interfaces.clone(),
            statements: unit
                .implementation
                .initialization
                .clone()
                .unwrap_or_default(),
        };
        self.register_block_types(&block)?;
        self.register_block_classes(&block)?;
        self.declare_block_vars(&block)?;
        self.register_block_functions(&block)?;
        // Unit initialization section (runs once, at load).
        for stmt in &block.statements {
            self.execute_stmt(stmt)?;
        }
        Ok(())
    }

    /// True when the cached `.ppu` may be consumed: it parses a mtime at
    /// least as new as the unit source's. A missing/ unreadable source means
    /// cache-only — consume the PPU.
    fn ppu_is_fresh(&self, ppu_path: &std::path::Path, unit_name: &str) -> bool {
        let ppu_mtime = match ppu_path.metadata().and_then(|m| m.modified()) {
            Ok(t) => t,
            Err(_) => return false,
        };
        let src_mtime = self
            .loader
            .find_unit_file(unit_name)
            .ok()
            .and_then(|p| p.metadata().ok())
            .and_then(|m| m.modified().ok());
        match src_mtime {
            Some(t) => ppu_mtime >= t,
            None => true,
        }
    }

    fn load_unit_from_source(&mut self, unit_name: &str) -> Result<crate::ast::Unit> {
        let (_path, source) = self
            .loader
            .load_unit_source(unit_name)
            .map_err(|e| anyhow::anyhow!("Unit '{}' not found: {:?}", unit_name, e))?;
        let mut parser = crate::parser::Parser::new(&source);
        parser
            .parse_unit()
            .map_err(|e| anyhow::anyhow!("Error parsing unit '{}': {}", unit_name, e))
    }

    /// Declare variables in a block
    /// Declare variables in a block
    pub fn declare_block_vars(&mut self, block: &Block) -> Result<()> {
        for var in &block.vars {
            let default_value = self.default_value_for_type(&var.variable_type)?;
            self.runtime.declare_variable(&var.name, default_value)?;
        }
        Ok(())
    }

    /// Create a default value for a given type
    /// Create a default value for a given type
    pub(super) fn default_value_for_type(&self, typ: &crate::ast::Type) -> Result<Value> {
        self.default_value_for_type_depth(typ, 0)
    }

    /// Depth-carrying variant of [`Self::default_value_for_type`]. The depth
    /// guard rejects circular type aliases (`type A = B; type B = A;`), which
    /// became reachable when alias resolution started consulting the
    /// registered type table.
    fn default_value_for_type_depth(&self, typ: &crate::ast::Type, depth: usize) -> Result<Value> {
        use crate::ast::{SimpleType, Type};
        if depth > 32 {
            return Err(anyhow::anyhow!(
                "Type alias resolution exceeded 32 levels (circular type alias?)"
            ));
        }
        Ok(match typ {
            Type::Simple(SimpleType::Integer) => Value::Integer(0),
            Type::Simple(SimpleType::Real) => Value::Real(0.0),
            Type::Simple(SimpleType::Boolean) => Value::Boolean(false),
            Type::Simple(SimpleType::String) => Value::String("".to_string()),
            Type::Simple(SimpleType::Char) => Value::Char('\0'),
            Type::Integer => Value::Integer(0),
            Type::Real => Value::Real(0.0),
            Type::Boolean => Value::Boolean(false),
            Type::Char => Value::Char('\0'),
            Type::String => Value::String("".to_string()),
            Type::WideString => Value::String("".to_string()),
            Type::Array {
                element_type,
                range,
                ..
            } => {
                let elem_default = self.default_value_for_type_depth(element_type, depth)?;
                if let Some((start, end)) = range {
                    let size = (end - start + 1).max(0) as usize;
                    Value::Array {
                        elements: vec![elem_default; size],
                        lower_bound: *start,
                    }
                } else {
                    Value::Array {
                        elements: vec![],
                        lower_bound: 0,
                    }
                }
            }
            Type::Record { fields, .. } => {
                let mut field_values = HashMap::new();
                for (name, field_type) in fields {
                    // Field keys are lowercased so reads/writes (which all
                    // lowercase their lookups, Pascal identifiers being
                    // case-insensitive) match regardless of source spelling.
                    field_values.insert(
                        name.to_lowercase(),
                        self.default_value_for_type_depth(field_type, depth)?,
                    );
                }
                Value::Record {
                    fields: field_values,
                    variant_tag: None,
                    type_name: None,
                }
            }
            Type::Alias { name, target_type } => {
                // Resolve named types through the registered type table first:
                // the parser stamps bare identifier aliases with a dummy
                // Integer target, so a named record type (`var p: TPoint`)
                // only becomes a real record value when its definition is
                // looked up here. Stamp the declared type name onto records so
                // operator overloads, reflection, and record-method dispatch
                // can key off it.
                if let Some(def) = self.types.get(&name.to_lowercase()) {
                    let mut value = self.default_value_for_type_depth(def, depth + 1)?;
                    if let Value::Record { type_name, .. } = &mut value
                        && type_name.is_none()
                    {
                        // Stamp the canonical declared spelling (from the type
                        // table, not the var-site spelling) so operator-overload
                        // keys and `TypeName()` are case-consistent.
                        let canonical = self
                            .type_names
                            .get(&name.to_lowercase())
                            .cloned()
                            .unwrap_or_else(|| name.clone());
                        *type_name = Some(canonical);
                    }
                    return Ok(value);
                }
                let mut value = self.default_value_for_type_depth(target_type, depth)?;
                if let Value::Record { type_name, .. } = &mut value
                    && type_name.is_none()
                {
                    *type_name = Some(name.clone());
                }
                value
            }
            Type::Enum { values } => {
                if let Some(first) = values.first() {
                    Value::Enum {
                        type_name: first.clone(),
                        ordinal: 0,
                    }
                } else {
                    Value::Nil
                }
            }
            Type::GenericInstance {
                base_type,
                type_arguments,
            } => {
                if let Some(def) = self.generic_types.get(base_type) {
                    self.check_generic_constraints(def, type_arguments)?;
                    let instantiated = def.instantiate(type_arguments)?;
                    self.default_value_for_type_depth(&instantiated, depth)?
                } else {
                    Value::Nil
                }
            }
            Type::Pointer(_) => Value::Nil,
            Type::Set { .. } => Value::Nil,
            Type::File { .. } => Value::Nil,
            _ => Value::Nil,
        })
    }

    /// Register type declarations (enum constants and generic types) in a block
    /// Register type declarations (enum constants and generic types) in a block
    pub fn register_block_types(&mut self, block: &Block) -> Result<()> {
        for type_decl in &block.types {
            if let Type::Enum { values } = &type_decl.type_definition {
                let type_name = type_decl.name.clone();
                for (i, value_name) in values.iter().enumerate() {
                    self.runtime.set_variable(
                        value_name,
                        Value::Enum {
                            type_name: type_name.clone(),
                            ordinal: i as i64,
                        },
                    );
                }
            }

            // Register named types: alias resolution (`var p: TPoint`) and
            // record-method dispatch look definitions up here.
            self.types.insert(
                type_decl.name.to_lowercase(),
                type_decl.type_definition.clone(),
            );
            self.type_names
                .insert(type_decl.name.to_lowercase(), type_decl.name.clone());

            // Delphi advanced-record operator overloads: `class operator
            // Add(A, B: TPoint): TPoint;` maps a binary operator to a named
            // implementation function (`TPoint.Add` — the qualified impl head,
            // registered in the function registry by `register_block_functions`).
            // Dispatch keys off the record's canonical `Type::Alias` name, the
            // same shape `type_of_value` produces from record values at runtime.
            if let Type::Record { methods, .. } = &type_decl.type_definition {
                for m in methods.iter().filter(|m| m.is_class_method) {
                    if let Some(op) = OverloadableOperator::from_operator_word(&m.name)
                        && m.parameters.len() == 2
                    {
                        self.operator_registry.register(OperatorOverload {
                            operator: op,
                            left_type: self.normalize_overload_param_type(
                                &m.parameters[0].param_type,
                                &type_decl.name,
                            ),
                            right_type: Some(self.normalize_overload_param_type(
                                &m.parameters[1].param_type,
                                &type_decl.name,
                            )),
                            return_type: m
                                .return_type
                                .clone()
                                .unwrap_or(Type::Simple(SimpleType::Integer)),
                            implementation: format!("{}.{}", type_decl.name, m.name),
                        });
                    }
                }
            }

            if !type_decl.type_parameters.is_empty() {
                self.generic_types.insert(
                    type_decl.name.clone(),
                    GenericTypeDefinition::new(
                        type_decl.name.clone(),
                        type_decl.type_parameters.clone(),
                        type_decl.type_definition.clone(),
                    ),
                );
            }
        }
        Ok(())
    }

    /// Register classes in a block
    /// Register classes in a block
    pub fn register_block_classes(&mut self, block: &Block) -> Result<()> {
        for iface in &block.interfaces {
            self.interface_registry.register(iface.clone());
        }
        for class_decl in &block.classes {
            if self.classes.contains_key(&class_decl.name) {
                return Err(anyhow::anyhow!(
                    "Class '{}' already defined",
                    class_decl.name
                ));
            }
            if self.runtime.is_verbose() {
                eprintln!("[interpreter] Registering class: {}", class_decl.name);
            }
            self.classes
                .insert(class_decl.name.clone(), class_decl.clone());
        }

        for class_decl in &block.classes {
            for iface_name in &class_decl.interfaces {
                if self.interface_registry.get(iface_name).is_some()
                    && !self.interface_registry.class_implements(
                        class_decl,
                        iface_name,
                        &self.classes,
                    )
                {
                    return Err(anyhow::anyhow!(
                        "Class '{}' does not implement interface '{}'",
                        class_decl.name,
                        iface_name
                    ));
                }
            }
        }
        Ok(())
    }

    /// Register a single class (validates interfaces when registry knows them)
    /// Register a single class (validates interfaces when registry knows them)
    pub fn register_class(&mut self, class_decl: &ClassDecl) -> Result<()> {
        if self.classes.contains_key(&class_decl.name) {
            return Err(anyhow::anyhow!(
                "Class '{}' already defined",
                class_decl.name
            ));
        }

        if self.runtime.is_verbose() {
            eprintln!("[interpreter] Registering class: {}", class_decl.name);
        }

        self.classes
            .insert(class_decl.name.clone(), class_decl.clone());

        for iface_name in &class_decl.interfaces {
            if self.interface_registry.get(iface_name).is_some()
                && !self
                    .interface_registry
                    .class_implements(class_decl, iface_name, &self.classes)
            {
                return Err(anyhow::anyhow!(
                    "Class '{}' does not implement interface '{}'",
                    class_decl.name,
                    iface_name
                ));
            }
        }
        Ok(())
    }

    /// Normalize a parsed parameter type for operator-overload keying so it
    /// matches the shapes `type_of_value` produces from runtime values:
    /// `Type::Simple(SimpleType::X)` → the primitive `Type::X` variant
    /// (`Value::Integer` keys as `Type::Integer`, not `Simple(Integer)`), and
    /// bare aliases naming this record type → the canonical declared spelling.
    fn normalize_overload_param_type(&self, typ: &Type, record_name: &str) -> Type {
        match typ {
            Type::Simple(SimpleType::Integer) => Type::Integer,
            Type::Simple(SimpleType::Real) => Type::Real,
            Type::Simple(SimpleType::Boolean) => Type::Boolean,
            Type::Simple(SimpleType::Char) => Type::Char,
            Type::Simple(SimpleType::String) => Type::String,
            Type::Alias { name, .. } if name.eq_ignore_ascii_case(record_name) => Type::Alias {
                name: record_name.to_string(),
                target_type: Box::new(Type::Simple(SimpleType::Integer)),
            },
            other => other.clone(),
        }
    }

    /// Register an interface declaration
    /// Register an interface declaration
    pub fn register_interface(&mut self, iface: crate::ast::InterfaceDecl) {
        self.interface_registry.register(iface);
    }

    /// Register a user-defined operator overload (the implementation is a function
    /// with the given name, already registered in the function table).
    /// Register a user-defined operator overload (the implementation is a function
    /// with the given name, already registered in the function table).
    pub fn register_operator_overload(&mut self, overload: OperatorOverload) {
        self.operator_registry.register(overload);
    }

    /// Map a runtime value to an AST `Type` used for overload keying.
    /// Map a runtime value to an AST `Type` used for overload keying.
    fn type_of_value(&self, v: &Value) -> Option<Type> {
        Some(match v {
            Value::Integer(_) => Type::Integer,
            Value::Real(_) => Type::Real,
            Value::Boolean(_) => Type::Boolean,
            Value::Char(_) => Type::Char,
            Value::String(_) => Type::String,
            Value::Record {
                type_name: Some(name),
                ..
            } => Type::Alias {
                name: name.clone(),
                target_type: Box::new(Type::Simple(SimpleType::Integer)),
            },
            Value::Object { class_name, .. } => Type::Alias {
                name: class_name.clone(),
                target_type: Box::new(Type::Simple(SimpleType::Integer)),
            },
            _ => return None,
        })
    }

    /// Try to resolve a binary op via a registered overload; returns None if no overload applies.
    /// Try to resolve a binary op via a registered overload; returns None if no overload applies.
    pub(super) fn try_operator_overload(
        &self,
        operator: &str,
        left: &Value,
        right: &Value,
    ) -> Option<String> {
        if self.operator_registry.is_empty() {
            return None;
        }
        let op = OverloadableOperator::from_operator_str(operator)?;
        let lt = self.type_of_value(left)?;
        let rt = self.type_of_value(right)?;
        self.operator_registry
            .lookup(&op, &lt, Some(&rt))
            .map(|o| o.implementation.clone())
    }

    /// Register functions and procedures in a block
    /// Register functions and procedures in a block
    pub fn register_block_functions(&mut self, block: &Block) -> Result<()> {
        FunctionConverter::register_from_block(
            &mut self.functions,
            &block.functions,
            &block.procedures,
        )
    }
}
