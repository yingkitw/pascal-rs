//! Function calls, OOP method dispatch, and property access (Interpreter impl).

use super::*;

impl Interpreter {
    /// Call a built-in or user function
    pub fn call_function(&mut self, name: &str, args: &[Value]) -> Result<Value> {
        // `inherited [Member][(args)]` dispatch.
        if name == "inherited" || name.starts_with("inherited.") {
            let member = name.strip_prefix("inherited.").filter(|s| !s.is_empty());
            return self.call_inherited(member, args);
        }

        // `receiver.Method(...)` / `ClassName.Constructor(...)` dispatch.
        if name.contains('.') {
            return self.call_dotted(name, args);
        }

        // If a variable of this name holds a closure, invoke it directly.
        // `binding_is_closure` early-outs when no live scope holds closures.
        if self.runtime.binding_is_closure(name) {
            return self.call_closure(name, args);
        }

        // Check built-in functions first
        if let Some((_, _, func)) = self.builtins.get_function(name) {
            return func(args);
        }

        if self.ffi.has(name) {
            return self.ffi.call(name, args);
        }

        // Check user-defined functions
        if let Some(user_func) = self.functions.get_function(name) {
            // Validate argument count
            if user_func.params().len() != args.len() {
                return Err(anyhow::anyhow!(
                    "Function '{}' expects {} arguments, got {}",
                    name,
                    user_func.params().len(),
                    args.len()
                ));
            }

            // Create new scope and push parameters
            self.scope_manager.enter_scope();
            self.runtime.enter_scope();
            for (param, arg) in user_func.params().iter().zip(args.iter()) {
                self.runtime.set_variable(&param.0, arg.clone());
            }

            let is_function = user_func.is_function();
            let func_name_lower = super::value::lower_key(name);

            // For functions, declare a result variable with the function's name
            if is_function {
                let default = match user_func.return_type_name() {
                    "integer" => Value::Integer(0),
                    "boolean" => Value::Boolean(false),
                    "real" | "float" => Value::Real(0.0),
                    "char" => Value::Char('\0'),
                    "string" => Value::String("".to_string()),
                    _ => Value::Nil,
                };
                self.runtime.set_variable(func_name_lower.as_ref(), default);
            }

            // Execute function body — `user_func` is an owned `Rc`, so the
            // body borrows from the local handle, not from `self`; no clone.
            let body_result = self.execute_block_stmts(&user_func.body().statements);

            // Read return value before exiting scope
            let return_value = if is_function {
                self.runtime
                    .get_variable_value(func_name_lower.as_ref())
                    .unwrap_or(Value::Nil)
            } else {
                Value::Nil
            };

            self.runtime.exit_scope();
            self.scope_manager.exit_scope();

            match body_result {
                Ok(()) => {
                    if is_function {
                        Ok(return_value)
                    } else {
                        Ok(Value::Nil)
                    }
                }
                Err(e) => {
                    if let Some(early) = e.downcast_ref::<EarlyReturn>() {
                        if let Some(val) = &early.value {
                            Ok(val.clone())
                        } else {
                            Ok(return_value)
                        }
                    } else {
                        Err(e)
                    }
                }
            }
        } else {
            // Unqualified method call inside a method body (implicit self).
            if let Some(Value::Object { class_name, .. }) = self.method_self.last() {
                let class_name = class_name.clone();
                if let Some((decl_class, method)) = self.find_method_ctx(&class_name, name) {
                    let obj = self.method_self.last().cloned().unwrap_or(Value::Nil);
                    let (result, _) =
                        self.invoke_method(obj, &method, args, Some("self"), &decl_class)?;
                    return Ok(result);
                }
            }
            Err(anyhow::anyhow!("Undefined function: {}", name))
        }
    }

    /// Dispatch a dotted call name (`a.b`, `obj.Method`, `ClassName.Constructor`).
    /// Dispatch a dotted call name (`a.b`, `obj.Method`, `ClassName.Constructor`).
    fn call_dotted(&mut self, name: &str, args: &[Value]) -> Result<Value> {
        let (recv, member) = name
            .rsplit_once('.')
            .ok_or_else(|| anyhow::anyhow!("Malformed member call: {}", name))?;
        match self.eval_variable(recv) {
            Ok(recv_val @ Value::Object { .. }) => {
                let Value::Object { class_name, .. } = &recv_val else {
                    unreachable!()
                };
                let class_name = class_name.clone();
                let (decl_class, method) =
                    self.find_method_ctx(&class_name, member).ok_or_else(|| {
                        anyhow::anyhow!("Class '{}' has no method '{}'", class_name, member)
                    })?;
                let (result, _) =
                    self.invoke_method(recv_val, &method, args, Some(recv), &decl_class)?;
                Ok(result)
            }
            // Record method call: `rec_var.Method(...)` on a named record type
            // (Delphi advanced records). Records are value types — the mutated
            // receiver is written back to its variable path after the call.
            Ok(recv_val @ Value::Record { .. }) => {
                let Value::Record {
                    type_name: Some(rec_type),
                    ..
                } = &recv_val
                else {
                    unreachable!()
                };
                let rec_type = rec_type.clone();
                self.invoke_record_method(&rec_type, member, recv_val, args, Some(recv.to_string()))
            }
            Ok(_) => Err(anyhow::anyhow!("'{}' is not an object", recv)),
            Err(e) => {
                // `ClassName.Member(...)`: only constructors are callable this way.
                if let Some(class) = self.find_class(recv) {
                    let class_name = class.name.clone();
                    let (decl_class, method) =
                        self.find_method_ctx(&class_name, member).ok_or_else(|| {
                            anyhow::anyhow!("Class '{}' has no method '{}'", class_name, member)
                        })?;
                    if method.is_constructor {
                        return self.instantiate_class(&class_name, &method, args, &decl_class);
                    }
                    return Err(anyhow::anyhow!(
                        "Class method '{}' on '{}' requires an instance",
                        member,
                        recv
                    ));
                }
                // `RecordType.ClassMember(args)` — class-level record members
                // (operator overload implementations like `TPoint.Add`) take
                // no instance receiver. Instance methods are NOT callable on
                // the type name in Delphi, so only `is_class_method` qualifies.
                if let Some(method) = self.find_record_method(recv, member)
                    && method.is_class_method
                {
                    return self.invoke_record_method(recv, member, Value::Nil, args, None);
                }
                Err(e)
            }
        }
    }

    /// Look up a registered class by name (case-insensitive).
    /// Look up a registered class by name (case-insensitive).
    pub(super) fn find_class(&self, name: &str) -> Option<&ClassDecl> {
        self.classes
            .values()
            .find(|c| c.name.eq_ignore_ascii_case(name))
    }

    /// Find a method signature declared on a named record type
    /// (`type TPoint = record ... procedure Init(...); end;`). Signatures only
    /// — the body is resolved from the qualified impl head at dispatch time.
    pub(super) fn find_record_method(&self, type_name: &str, member: &str) -> Option<MethodDecl> {
        let def = self.types.get(&type_name.to_lowercase())?;
        let Type::Record { methods, .. } = def else {
            return None;
        };
        methods
            .iter()
            .find(|m| m.name.eq_ignore_ascii_case(member))
            .cloned()
    }

    /// Case-insensitive function-registry lookup (Pascal identifiers are
    /// case-insensitive; registry keys keep source spelling). Returns the
    /// registered key along with the function.
    pub(super) fn find_function_ci(
        &self,
        name: &str,
    ) -> Option<(String, std::rc::Rc<UserFunction>)> {
        self.functions
            .function_names()
            .into_iter()
            .find(|n| n.eq_ignore_ascii_case(name))
            .and_then(|key| {
                self.functions
                    .get_function(&key)
                    .map(|f| (key.clone(), f.clone()))
            })
    }

    /// Dispatch a record method call: resolve the signature declared on the
    /// record type, attach the body from the qualified impl head
    /// (`procedure TPoint.Init(...);`), then run it through `invoke_method`
    /// (receiver stack, result vars, EarlyReturn, value-type write-back).
    pub(super) fn invoke_record_method(
        &mut self,
        type_name: &str,
        member: &str,
        receiver: Value,
        args: &[Value],
        writeback: Option<String>,
    ) -> Result<Value> {
        let Some(mut method) = self.find_record_method(type_name, member) else {
            return Err(anyhow::anyhow!(
                "Record type '{}' has no method '{}'",
                type_name,
                member
            ));
        };
        let qualified = format!("{}.{}", type_name, member);
        let Some((_, func)) = self.find_function_ci(&qualified) else {
            return Err(anyhow::anyhow!(
                "Record method '{}.{}' is declared but has no implementation",
                type_name,
                member
            ));
        };
        method.block = Some(func.body().clone());
        let (result, _) =
            self.invoke_method(receiver, &method, args, writeback.as_deref(), type_name)?;
        Ok(result)
    }

    /// Find a method by name, walking the inheritance chain from `class_name`
    /// upward so the most-derived override wins (virtual dispatch).
    /// Returns `(declaring_class_name, method)` — the class the method was
    /// found in, needed for `inherited` dispatch.
    /// Find a method by name, walking the inheritance chain from `class_name`
    /// upward so the most-derived override wins (virtual dispatch).
    /// Returns `(declaring_class_name, method)` — the class the method was
    /// found in, needed for `inherited` dispatch.
    pub(super) fn find_method_ctx(
        &self,
        class_name: &str,
        method_name: &str,
    ) -> Option<(String, MethodDecl)> {
        let mut current = class_name.to_string();
        let mut seen = std::collections::HashSet::new();
        while seen.insert(current.to_lowercase()) {
            let class = self.find_class(&current)?;
            if let Some(m) = class
                .methods
                .iter()
                .find(|m| m.name.eq_ignore_ascii_case(method_name))
            {
                return Some((class.name.clone(), m.clone()));
            }
            current = class.parent.clone()?;
        }
        None
    }

    /// Find a property by name, walking the inheritance chain like `find_method_ctx`.
    /// Returns `(declaring_class_name, property)`.
    /// Find a property by name, walking the inheritance chain like `find_method_ctx`.
    /// Returns `(declaring_class_name, property)`.
    pub(super) fn find_property_ctx(
        &self,
        class_name: &str,
        prop_name: &str,
    ) -> Option<(String, PropertyDecl)> {
        let mut current = class_name.to_string();
        let mut seen = std::collections::HashSet::new();
        while seen.insert(current.to_lowercase()) {
            let class = self.find_class(&current)?;
            if let Some(p) = class
                .properties
                .iter()
                .find(|p| p.name.eq_ignore_ascii_case(prop_name))
            {
                return Some((class.name.clone(), p.clone()));
            }
            current = class.parent.clone()?;
        }
        None
    }

    /// Attempt an indexed-property read for `obj.Prop[i, j, ...]`.
    /// `root` is the dotted variable path (`obj.Prop`), `index_exprs` the
    /// subscripts in source order. Returns `Ok(None)` when `root` does not
    /// resolve to an indexed property (caller falls back to `__index__`).
    /// Attempt an indexed-property read for `obj.Prop[i, j, ...]`.
    /// `root` is the dotted variable path (`obj.Prop`), `index_exprs` the
    /// subscripts in source order. Returns `Ok(None)` when `root` does not
    /// resolve to an indexed property (caller falls back to `__index__`).
    pub(super) fn try_indexed_property_read(
        &mut self,
        root: &str,
        index_exprs: &[&Expr],
    ) -> Result<Option<Value>> {
        let Some((recv, member)) = root.rsplit_once('.') else {
            return Ok(None);
        };
        let Ok(recv_val) = self.eval_variable(recv) else {
            return Ok(None);
        };
        let Value::Object { class_name, .. } = &recv_val else {
            return Ok(None);
        };
        let class_name = class_name.clone();
        let Some((_, prop)) = self.find_property_ctx(&class_name, member) else {
            return Ok(None);
        };
        if !prop.is_indexed {
            return Ok(None);
        }
        let indices = index_exprs
            .iter()
            .map(|e| self.eval_expr(e))
            .collect::<Result<Vec<_>>>()?;
        let v = self.read_property(&recv_val, &class_name, &prop, &indices, Some(recv))?;
        Ok(Some(v))
    }

    /// Attempt an indexed-property write for `obj.Prop[i] := v`.
    /// Returns `Ok(true)` when the write was handled.
    /// Attempt an indexed-property write for `obj.Prop[i] := v`.
    /// Returns `Ok(true)` when the write was handled.
    pub(super) fn try_indexed_property_write(
        &mut self,
        root: &str,
        index_exprs: &[&Expr],
        value: Value,
    ) -> Result<bool> {
        let Some((recv, member)) = root.rsplit_once('.') else {
            return Ok(false);
        };
        let Ok(recv_val) = self.eval_variable(recv) else {
            return Ok(false);
        };
        let Value::Object { class_name, .. } = &recv_val else {
            return Ok(false);
        };
        let class_name = class_name.clone();
        let Some((_, prop)) = self.find_property_ctx(&class_name, member) else {
            return Ok(false);
        };
        if !prop.is_indexed {
            return Ok(false);
        }
        let indices = index_exprs
            .iter()
            .map(|e| self.eval_expr(e))
            .collect::<Result<Vec<_>>>()?;
        self.write_property(&recv_val, &class_name, &prop, &indices, value, Some(recv))?;
        Ok(true)
    }

    /// Element write through an object/record field: `obj.Field[i] := v`,
    /// `a.b.Field[i] := v`, or unqualified `Field[i] := v` inside a method
    /// (field of `self`). `set_nested_element` only sees scope variables, so
    /// these route through the owning composite value. Returns `Ok(false)`
    /// when `root` is not a composite field (caller falls back).
    /// Element write through an object/record field: `obj.Field[i] := v`,
    /// `a.b.Field[i] := v`, or unqualified `Field[i] := v` inside a method
    /// (field of `self`). `set_nested_element` only sees scope variables, so
    /// these route through the owning composite value. Returns `Ok(false)`
    /// when `root` is not a composite field (caller falls back).
    pub(super) fn try_object_field_index_write(
        &mut self,
        root: &str,
        indices: &[i64],
        value: Value,
    ) -> Result<bool> {
        // A scope variable of this name wins — locals shadow fields.
        if self.runtime.get_variable_value(root).is_some() {
            return Ok(false);
        }
        if let Some((recv, field)) = root.rsplit_once('.') {
            let Ok(mut recv_val) = self.eval_variable(recv) else {
                return Ok(false);
            };
            let fields = match &mut recv_val {
                Value::Object { fields, .. } | Value::Record { fields, .. } => fields,
                _ => return Ok(false),
            };
            let Some(slot) = fields.get_mut(&field.to_lowercase()) else {
                return Ok(false);
            };
            RuntimeEnvironment::set_element_at(slot, indices, value)?;
            self.assign_variable(recv, recv_val)?;
            return Ok(true);
        }
        // Unqualified name inside a method body: field of the receiver.
        if let Some(obj) = self.method_self.last_mut() {
            let fields = match obj {
                Value::Object { fields, .. } | Value::Record { fields, .. } => fields,
                _ => return Ok(false),
            };
            if let Some(slot) = fields.get_mut(&root.to_lowercase()) {
                RuntimeEnvironment::set_element_at(slot, indices, value)?;
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// Flatten nested `__index__` calls down to a variable root, collecting
    /// index expressions in source order.
    /// Flatten nested `__index__` calls down to a variable root, collecting
    /// index expressions in source order.
    pub(super) fn flatten_index_root<'e>(
        expr: &'e Expr,
        indices: &mut Vec<&'e Expr>,
    ) -> Option<&'e str> {
        match expr {
            Expr::Variable(n) => Some(n.as_str()),
            Expr::FunctionCall { name, arguments }
                if name == "__index__" && arguments.len() == 2 =>
            {
                let root = Self::flatten_index_root(&arguments[0], indices)?;
                indices.push(&arguments[1]);
                Some(root)
            }
            _ => None,
        }
    }

    /// Resolve a read/write specifier name: the parser can't tell fields from
    /// methods, so prefer a same-named field and fall back to a method call.
    /// Resolve a read/write specifier name: the parser can't tell fields from
    /// methods, so prefer a same-named field and fall back to a method call.
    fn specifier_name(spec: &MethodSpecifier) -> &str {
        match spec {
            MethodSpecifier::Field(n) | MethodSpecifier::Method(n) => n,
        }
    }

    /// Read a property through its `read` specifier: a field name reads the
    /// field directly; a method name invokes the getter on the receiver.
    /// `index_args` carries the subscript values for indexed properties.
    /// Read a property through its `read` specifier: a field name reads the
    /// field directly; a method name invokes the getter on the receiver.
    /// `index_args` carries the subscript values for indexed properties.
    pub(super) fn read_property(
        &mut self,
        recv_val: &Value,
        class_name: &str,
        prop: &PropertyDecl,
        index_args: &[Value],
        writeback: Option<&str>,
    ) -> Result<Value> {
        if prop.is_indexed && index_args.is_empty() {
            return Err(anyhow::anyhow!(
                "indexed property '{}' requires subscript(s)",
                prop.name
            ));
        }
        match prop.read_specifier.as_ref() {
            Some(spec) => {
                let name = Self::specifier_name(spec);
                if let Value::Object { fields, .. } = recv_val
                    && fields.contains_key(&name.to_lowercase())
                {
                    if prop.is_indexed {
                        return Err(anyhow::anyhow!(
                            "indexed property '{}' requires method accessors",
                            prop.name
                        ));
                    }
                    return Ok(Self::read_field_path(recv_val, name));
                }
                let (decl_class, method) =
                    self.find_method_ctx(class_name, name).ok_or_else(|| {
                        anyhow::anyhow!(
                            "property '{}' read accessor '{}' not found",
                            prop.name,
                            name
                        )
                    })?;
                let (result, _) = self.invoke_method(
                    recv_val.clone(),
                    &method,
                    index_args,
                    writeback,
                    &decl_class,
                )?;
                Ok(result)
            }
            None => Err(anyhow::anyhow!(
                "property '{}' has no read accessor",
                prop.name
            )),
        }
    }

    /// Write a property through its `write` specifier: a field name writes the
    /// field directly; a method name invokes the setter with index args plus
    /// the value as the final argument.
    /// Write a property through its `write` specifier: a field name writes the
    /// field directly; a method name invokes the setter with index args plus
    /// the value as the final argument.
    pub(super) fn write_property(
        &mut self,
        recv_val: &Value,
        class_name: &str,
        prop: &PropertyDecl,
        index_args: &[Value],
        value: Value,
        writeback: Option<&str>,
    ) -> Result<()> {
        if prop.is_indexed && index_args.is_empty() {
            return Err(anyhow::anyhow!(
                "indexed property '{}' requires subscript(s)",
                prop.name
            ));
        }
        match prop.write_specifier.as_ref() {
            Some(spec) => {
                let name = Self::specifier_name(spec);
                if let Value::Object { fields, .. } = recv_val
                    && fields.contains_key(&name.to_lowercase())
                {
                    if prop.is_indexed {
                        return Err(anyhow::anyhow!(
                            "indexed property '{}' requires method accessors",
                            prop.name
                        ));
                    }
                    let mut obj = recv_val.clone();
                    Self::write_field_path(&mut obj, name, value);
                    if let Some(path) = writeback {
                        self.assign_variable(path, obj)?;
                    }
                    return Ok(());
                }
                let (decl_class, method) =
                    self.find_method_ctx(class_name, name).ok_or_else(|| {
                        anyhow::anyhow!(
                            "property '{}' write accessor '{}' not found",
                            prop.name,
                            name
                        )
                    })?;
                let mut args = index_args.to_vec();
                args.push(value);
                let (_, final_self) =
                    self.invoke_method(recv_val.clone(), &method, &args, None, &decl_class)?;
                if let Some(path) = writeback {
                    self.assign_variable(path, final_self)?;
                }
                Ok(())
            }
            None => Err(anyhow::anyhow!(
                "property '{}' has no write accessor",
                prop.name
            )),
        }
    }

    /// Dispatch an `inherited [Member][(args)]` call: resolves `member` (or the
    /// current method when omitted) starting from the parent of the class that
    /// declared the currently executing method.
    /// Dispatch an `inherited [Member][(args)]` call: resolves `member` (or the
    /// current method when omitted) starting from the parent of the class that
    /// declared the currently executing method.
    pub(super) fn call_inherited(&mut self, member: Option<&str>, args: &[Value]) -> Result<Value> {
        let (declaring_class, current_method) = self
            .method_context
            .last()
            .cloned()
            .ok_or_else(|| anyhow::anyhow!("inherited is only valid inside a method body"))?;
        let method_name = member.unwrap_or(&current_method).to_string();
        let parent = self
            .find_class(&declaring_class)
            .and_then(|c| c.parent.clone())
            .ok_or_else(|| anyhow::anyhow!("class '{}' has no parent", declaring_class))?;
        let (decl_class, method) =
            self.find_method_ctx(&parent, &method_name).ok_or_else(|| {
                anyhow::anyhow!(
                    "no inherited method '{}' in parent of '{}'",
                    method_name,
                    declaring_class
                )
            })?;
        let obj = self
            .method_self
            .last()
            .cloned()
            .ok_or_else(|| anyhow::anyhow!("inherited is only valid inside a method body"))?;
        let (result, _) = self.invoke_method(obj, &method, args, Some("self"), &decl_class)?;
        Ok(result)
    }

    /// Create a `Value::Object` with default field values (inherited fields
    /// first, derived fields overriding) and run the constructor body.
    /// Create a `Value::Object` with default field values (inherited fields
    /// first, derived fields overriding) and run the constructor body.
    pub(super) fn instantiate_class(
        &mut self,
        class_name: &str,
        constructor: &MethodDecl,
        args: &[Value],
        declaring_class: &str,
    ) -> Result<Value> {
        let mut chain = Vec::new();
        let mut current = class_name.to_string();
        let mut seen = std::collections::HashSet::new();
        while seen.insert(current.to_lowercase()) {
            let Some(class) = self.find_class(&current) else {
                break;
            };
            chain.push(class.name.clone());
            match &class.parent {
                Some(p) => current = p.clone(),
                None => break,
            }
        }
        chain.reverse();

        let mut fields = HashMap::new();
        for name in chain {
            if let Some(class) = self.find_class(&name) {
                for f in &class.fields {
                    fields.insert(
                        f.name.to_lowercase(),
                        self.default_value_for_type(&f.field_type)?,
                    );
                }
            }
        }

        let obj = Value::Object {
            class_name: class_name.to_string(),
            fields,
        };
        let (_, final_self) = self.invoke_method(obj, constructor, args, None, declaring_class)?;
        Ok(final_self)
    }

    /// Invoke a class method body with `receiver` bound as `self`.
    /// Unqualified field accesses inside the body read/write the receiver's
    /// fields; locals and parameters shadow them. If `writeback` is `Some`,
    /// the (possibly mutated) receiver is stored back to that variable path.
    /// Returns `(method_result, final_receiver)` — the receiver is returned so
    /// constructors can yield the initialized object.
    /// Invoke a class method body with `receiver` bound as `self`.
    /// Unqualified field accesses inside the body read/write the receiver's
    /// fields; locals and parameters shadow them. If `writeback` is `Some`,
    /// the (possibly mutated) receiver is stored back to that variable path.
    /// Returns `(method_result, final_receiver)` — the receiver is returned so
    /// constructors can yield the initialized object.
    pub(super) fn invoke_method(
        &mut self,
        receiver: Value,
        method: &MethodDecl,
        args: &[Value],
        writeback: Option<&str>,
        declaring_class: &str,
    ) -> Result<(Value, Value)> {
        if method.parameters.len() != args.len() {
            return Err(anyhow::anyhow!(
                "Method '{}' expects {} arguments, got {}",
                method.name,
                method.parameters.len(),
                args.len()
            ));
        }
        let Some(body) = method.block.clone() else {
            return Err(anyhow::anyhow!("Method '{}' has no body", method.name));
        };
        let default = match &method.return_type {
            Some(t) => self.default_value_for_type(t)?,
            None => Value::Nil,
        };

        self.method_self.push(receiver);
        self.method_context
            .push((declaring_class.to_string(), method.name.clone()));
        self.scope_manager.enter_scope();
        self.runtime.enter_scope();
        if let Err(e) = self.declare_block_vars(&body) {
            self.method_self.pop();
            self.method_context.pop();
            self.runtime.exit_scope();
            self.scope_manager.exit_scope();
            return Err(e);
        }
        for (param, arg) in method.parameters.iter().zip(args.iter()) {
            self.runtime.set_variable(&param.name, arg.clone());
        }
        // Pascal allows returning via `Result` or the method name.
        self.runtime.set_variable("result", Value::Nil);
        self.runtime.set_variable(&method.name, Value::Nil);

        let body_result = self.execute_block_stmts(&body.statements);

        let return_value = if method.return_type.is_some() {
            let name_lower = method.name.to_lowercase();
            self.runtime
                .get_variable_value(&name_lower)
                .filter(|v| *v != Value::Nil)
                .or_else(|| {
                    self.runtime
                        .get_variable_value("result")
                        .filter(|v| *v != Value::Nil)
                })
                .unwrap_or(default)
        } else {
            Value::Nil
        };

        // Pop before write-back so `self.x` paths target the enclosing frame.
        let final_self = self.method_self.pop().unwrap_or(Value::Nil);
        self.method_context.pop();
        self.runtime.exit_scope();
        self.scope_manager.exit_scope();
        // Write back after exiting the method scope: `set_variable` targets the
        // innermost scope, so doing this earlier would shadow the receiver.
        if let Some(path) = writeback {
            self.assign_variable(path, final_self.clone())?;
        }

        match body_result {
            Ok(()) => Ok((return_value, final_self)),
            Err(e) => {
                if let Some(early) = e.downcast_ref::<EarlyReturn>() {
                    Ok((early.value.clone().unwrap_or(return_value), final_self))
                } else {
                    Err(e)
                }
            }
        }
    }

    /// Call a procedure (function that returns Nil). Object results are
    /// tolerated so constructor calls like `inherited Create;` work as statements.
    /// Call a procedure (function that returns Nil). Object results are
    /// tolerated so constructor calls like `inherited Create;` work as statements.
    pub fn call_procedure(&mut self, name: &str, args: &[Value]) -> Result<()> {
        let result = self.call_function(name, args)?;
        if result != Value::Nil && !matches!(result, Value::Object { .. }) {
            return Err(anyhow::anyhow!("Procedure {} returned a value", name));
        }
        Ok(())
    }

    /// Invoke a closure stored in variable `name`.
    /// Invoke a closure stored in variable `name`.
    fn call_closure(&mut self, name: &str, args: &[Value]) -> Result<Value> {
        let closure = match self.runtime.get_variable_value(name) {
            Some(Value::Closure { .. }) => self.runtime.get_variable_value(name).unwrap(),
            _ => return Err(anyhow::anyhow!("{} is not callable", name)),
        };
        let Value::Closure {
            params,
            body,
            is_function,
            return_type_name,
            captured,
        } = closure
        else {
            return Err(anyhow::anyhow!("{} is not callable", name));
        };

        if params.len() != args.len() {
            return Err(anyhow::anyhow!(
                "Closure expects {} arguments, got {}",
                params.len(),
                args.len()
            ));
        }

        self.scope_manager.enter_scope();
        self.runtime.enter_scope();
        // Restore captured environment first so parameters shadow them.
        for (k, v) in &captured {
            self.runtime.set_variable(k, v.clone());
        }
        for ((pname, _), arg) in params.iter().zip(args.iter()) {
            self.runtime.set_variable(pname, arg.clone());
        }
        if is_function {
            let default = match return_type_name.as_str() {
                "integer" => Value::Integer(0),
                "boolean" => Value::Boolean(false),
                "real" | "float" => Value::Real(0.0),
                "char" => Value::Char('\0'),
                "string" => Value::String(String::new()),
                _ => Value::Nil,
            };
            // Pascal allows returning via either `Result` or the function/closure name.
            self.runtime.set_variable("result", default.clone());
            self.runtime.set_variable(name, default);
        }

        let body_statements = body.statements.clone();
        let body_result = self.execute_block_stmts(&body_statements);
        let return_value = if is_function {
            self.runtime
                .get_variable_value("result")
                .or_else(|| self.runtime.get_variable_value(&name.to_lowercase()))
                .unwrap_or(Value::Nil)
        } else {
            Value::Nil
        };

        self.runtime.exit_scope();
        self.scope_manager.exit_scope();

        match body_result {
            Ok(()) => Ok(return_value),
            Err(e) => {
                if let Some(early) = e.downcast_ref::<EarlyReturn>() {
                    Ok(early.value.clone().unwrap_or(return_value))
                } else {
                    Err(e)
                }
            }
        }
    }

    /// Execute multiple statements (for blocks)
    /// Collect index chain from nested __index__ expressions.
    /// Returns (root_variable_name, index_expressions).
    pub(super) fn collect_index_chain(expr: &Expr) -> Option<(&str, Vec<&Expr>)> {
        match expr {
            Expr::Variable(name) => Some((name.as_str(), vec![])),
            Expr::FunctionCall { name, arguments }
                if name == "__index__" && arguments.len() == 2 =>
            {
                let (root, mut indices) = Self::collect_index_chain(&arguments[0])?;
                indices.push(&arguments[1]);
                Some((root, indices))
            }
            _ => None,
        }
    }
}
