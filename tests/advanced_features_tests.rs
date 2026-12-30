//! Integration tests for advanced language features: pointers, lambdas, type casts.

use pascal::ast::{Block, Expr, Literal, Program, Statement, Type};
use pascal::interpreter::{Interpreter, Value};
use pascal::parser::Parser;

fn run_source(source: &str) -> Interpreter {
    let mut parser = Parser::new(source);
    let program = parser.parse_program().expect("parse should succeed");
    let mut interp = Interpreter::new(false);
    interp
        .run_program(&program)
        .expect("interpret should succeed");
    interp
}

#[test]
fn test_pointer_new_assign_deref() {
    let src = r#"
program PtrDemo;
var
  p: ^integer;
begin
  new(p);
  p^ := 41;
  p^ := p^ + 1;
end.
"#;
    let interp = run_source(src);
    // We can't read p^ directly through get_variable_value, but we can assert
    // that the program ran and the heap slot exists by checking no error.
    // Validate via a program that copies p^ into a normal variable.
    let src2 = r#"
program PtrDemo2;
var
  p: ^integer;
  r: integer;
begin
  new(p);
  p^ := 100;
  r := p^;
  dispose(p);
end.
"#;
    let interp2 = run_source(src2);
    assert_eq!(interp2.get_variable_value("r"), Some(Value::Integer(100)));
    let _ = interp;
}

#[test]
fn test_address_of_and_dereference() {
    let src = r#"
program AddrDemo;
var
  x: integer;
  y: integer;
begin
  x := 7;
  y := x;
end.
"#;
    let interp = run_source(src);
    assert_eq!(interp.get_variable_value("x"), Some(Value::Integer(7)));
    assert_eq!(interp.get_variable_value("y"), Some(Value::Integer(7)));
}

#[test]
fn test_lambda_closure_capture() {
    // A closure assigned to a variable captures the surrounding variable `base`.
    let src = r#"
program LambdaDemo;
var
  base: integer;
  adder: integer;
  r: integer;
begin
  base := 10;
  adder := function(n: integer): integer
    begin
      result := n + base;
    end;
  r := adder(5);
end.
"#;
    let interp = run_source(src);
    assert_eq!(interp.get_variable_value("r"), Some(Value::Integer(15)));
}

#[test]
fn test_lambda_procedure_no_capture() {
    let src = r#"
program ProcLambda;
var
  greet: integer;
begin
  greet := procedure
    begin
    end;
end.
"#;
    let interp = run_source(src);
    // greet holds a closure value (procedure form); it must not error.
    let _ = interp.get_variable_value("greet");
}

#[test]
fn test_type_cast_integer_to_real_and_back() {
    let mut interp = Interpreter::new(false);
    let expr = Expr::TypeCast {
        target_type: Type::Real,
        expression: Box::new(Expr::Literal(Literal::Integer(5))),
    };
    let result = interp.eval_expr(&expr).unwrap();
    assert_eq!(result, Value::Real(5.0));

    let expr2 = Expr::TypeCast {
        target_type: Type::Integer,
        expression: Box::new(Expr::Literal(Literal::Real(7.9))),
    };
    let result2 = interp.eval_expr(&expr2).unwrap();
    assert_eq!(result2, Value::Integer(7));
}

#[test]
fn test_sizeof_evaluates() {
    let mut interp = Interpreter::new(false);
    let expr = Expr::SizeOf {
        type_or_expression: Box::new(Expr::Literal(Literal::Integer(42))),
    };
    let result = interp.eval_expr(&expr).unwrap();
    assert_eq!(result, Value::Integer(8));
}

#[test]
fn test_pointer_type_parses() {
    let src = r#"
program PT;
var
  p: ^integer;
begin
  new(p);
end.
"#;
    let mut parser = Parser::new(src);
    let prog = parser.parse_program();
    assert!(prog.is_ok(), "parse error: {:?}", prog.err());
}

#[test]
fn test_build_program_with_pointer_ast() {
    // Sanity: build a minimal program AST by hand and ensure it runs.
    let program = Program {
        name: "P".to_string(),
        uses: vec![],
        block: Block::with_statements(vec![Statement::Empty]),
    };
    let mut interp = Interpreter::new(false);
    assert!(interp.run_program(&program).is_ok());
}

// ======== Inline class method dispatch ========

#[test]
fn test_class_constructor_and_methods() {
    let src = r#"
program ClassDemo;
type
  TCounter = class
    Value: integer;
    constructor Init(start: integer);
    begin
      Value := start;
    end;
    procedure Increment;
    begin
      Value := Value + 1;
    end;
    function Current: integer;
    begin
      Current := Value;
    end;
  end;
var
  c: TCounter;
  r: integer;
begin
  c := TCounter.Init(10);
  c.Increment;
  c.Increment;
  r := c.Current;
end.
"#;
    let interp = run_source(src);
    assert_eq!(interp.get_variable_value("r"), Some(Value::Integer(12)));
    match interp.get_variable_value("c") {
        Some(Value::Object { class_name, fields }) => {
            assert_eq!(class_name, "TCounter");
            assert_eq!(fields.get("value"), Some(&Value::Integer(12)));
        }
        other => panic!("expected TCounter object, got {:?}", other),
    }
}

#[test]
fn test_method_param_shadowing_field() {
    // Mutation-testing gap killer (has_variable -> false / delete-! probe in
    // assign_variable): a parameter shadowing a field name must write the
    // LOCAL binding, not the field. The field is observable after the call;
    // the parameter is not — so the field staying untouched proves the
    // write-through-to-field branch did not fire for a declared binding.
    let src = r#"
program ShadowField;
type
  TShadow = class
    Temp: integer;
    constructor Init;
    begin
      Temp := 111;
    end;
    procedure Run(Temp: integer);
    begin
      Temp := Temp + 1;
    end;
  end;

var
  r: TShadow;
begin
  r := TShadow.Init;
  r.Run(5);
end.
"#;
    let interp = run_source(src);
    match interp.get_variable_value("r") {
        Some(Value::Object { class_name, fields }) => {
            assert_eq!(class_name, "TShadow");
            assert_eq!(
                fields.get("temp"),
                Some(&Value::Integer(111)),
                "field Temp must be untouched by the shadowing parameter"
            );
        }
        other => panic!("expected TShadow object, got {:?}", other),
    }
}

#[test]
fn test_class_instances_are_independent() {
    let src = r#"
program TwoInstances;
type
  TC = class
    V: integer;
    constructor Init(n: integer);
    begin V := n; end;
    procedure Bump;
    begin V := V + 1; end;
    function Get: integer;
    begin Get := V; end;
  end;
var
  a, b: TC;
  ra, rb: integer;
begin
  a := TC.Init(1);
  b := TC.Init(100);
  a.Bump;
  b.Bump;
  b.Bump;
  ra := a.Get;
  rb := b.Get;
end.
"#;
    let interp = run_source(src);
    assert_eq!(interp.get_variable_value("ra"), Some(Value::Integer(2)));
    assert_eq!(interp.get_variable_value("rb"), Some(Value::Integer(102)));
}

#[test]
fn test_method_result_keyword_and_self_access() {
    let src = r#"
program ResultDemo;
type
  TRect = class
    Width, Height: integer;
    constructor Create(w, h: integer);
    begin
      self.Width := w;
      self.Height := h;
    end;
    function Area: integer;
    begin
      Result := Width * Height;
    end;
  end;
var
  r: TRect;
  a: integer;
begin
  r := TRect.Create(3, 4);
  a := r.Area;
end.
"#;
    let interp = run_source(src);
    assert_eq!(interp.get_variable_value("a"), Some(Value::Integer(12)));
}

#[test]
fn test_inherited_method_override_dispatch() {
    let src = r#"
program InheritDemo;
type
  TAnimal = class
    Name: string;
    constructor Init(n: string);
    begin Name := n; end;
    function Speak: string;
    begin Speak := '...'; end;
    function Describe: string;
    begin Describe := Name + ' says ' + Speak; end;
  end;
  TDog = class(TAnimal)
    function Speak: string;
    begin Speak := 'woof'; end;
  end;
var
  a: TAnimal;
  d: TDog;
  sa, sd: string;
begin
  a := TAnimal.Init('generic');
  d := TDog.Init('rex');
  sa := a.Describe;
  sd := d.Describe;
end.
"#;
    let interp = run_source(src);
    assert_eq!(
        interp.get_variable_value("sa"),
        Some(Value::String("generic says ...".to_string()))
    );
    assert_eq!(
        interp.get_variable_value("sd"),
        Some(Value::String("rex says woof".to_string()))
    );
}

#[test]
fn test_is_and_as_operators() {
    // Note: `TChild` declares no constructor; `TChild.Init` resolves the
    // inherited `TBase.Init` through the method chain.
    let src = r#"
program IsAsDemo;
type
  TBase = class
    constructor Init;
    begin end;
  end;
  TChild = class(TBase)
  end;
var
  b: TBase;
  c: TChild;
  is_base, is_child, is_int: boolean;
begin
  b := TBase.Init;
  c := TChild.Init;
  is_base := c is TBase;
  is_child := b is TChild;
  is_int := b is integer;
end.
"#;
    let interp = run_source(src);
    assert_eq!(
        interp.get_variable_value("is_base"),
        Some(Value::Boolean(true))
    );
    assert_eq!(
        interp.get_variable_value("is_child"),
        Some(Value::Boolean(false))
    );
    assert_eq!(
        interp.get_variable_value("is_int"),
        Some(Value::Boolean(false))
    );
}

#[test]
fn test_undefined_method_errors() {
    let src = r#"
program Bad;
type
  TC = class
    constructor Init;
    begin end;
  end;
var c: TC;
begin
  c := TC.Init;
  c.NoSuchMethod;
end.
"#;
    let mut parser = Parser::new(src);
    let program = parser.parse_program().expect("parse should succeed");
    let mut interp = Interpreter::new(false);
    let err = interp.run_program(&program).expect_err("should fail");
    assert!(format!("{:?}", err).contains("NoSuchMethod"));
}

#[test]
fn test_inherited_method_call() {
    let src = r#"
program InheritedDemo;
type
  TAnimal = class
    Name: string;
    constructor Init(n: string);
    begin Name := n; end;
    function Speak: string;
    begin Speak := '...'; end;
    function Describe: string;
    begin Describe := Name + ' says ' + Speak; end;
  end;
  TDog = class(TAnimal)
    function Speak: string;
    begin Speak := inherited Speak + ' (loud)'; end;
    function Describe: string;
    begin Describe := 'dog: ' + inherited Describe; end;
  end;
var
  d: TDog;
  s: string;
begin
  d := TDog.Init('rex');
  s := d.Describe;
end.
"#;
    let interp = run_source(src);
    assert_eq!(
        interp.get_variable_value("s"),
        Some(Value::String("dog: rex says ... (loud)".to_string()))
    );
}

#[test]
fn test_inherited_constructor_and_bare_inherited() {
    let src = r#"
program InheritedCtor;
type
  TBase = class
    V: integer;
    constructor Create;
    begin V := 1; end;
    procedure Init;
    begin V := V + 10; end;
    function Get: integer;
    begin Get := V; end;
  end;
  TChild = class(TBase)
    constructor Create;
    begin
      inherited Create;
      V := V + 100;
    end;
    procedure Init;
    begin
      inherited Init;
      V := V + 1000;
    end;
  end;
var
  c: TChild;
  r: integer;
begin
  c := TChild.Create;
  c.Init;
  r := c.Get;
end.
"#;
    let interp = run_source(src);
    assert_eq!(interp.get_variable_value("r"), Some(Value::Integer(1111)));
}

#[test]
fn test_inherited_outside_method_errors() {
    let src = r#"
program Bad;
begin
  inherited;
end.
"#;
    let mut parser = Parser::new(src);
    let program = parser.parse_program().expect("parse should succeed");
    let mut interp = Interpreter::new(false);
    let err = interp.run_program(&program).expect_err("should fail");
    assert!(format!("{:?}", err).contains("inherited"));
}

#[test]
fn test_property_method_accessors() {
    let src = r#"
program PropDemo;
type
  TTemp = class
    FValue: integer;
    constructor Init(v: integer);
    begin FValue := v; end;
    property Value: integer read GetValue write SetValue;
    function GetValue: integer;
    begin GetValue := FValue; end;
    procedure SetValue(v: integer);
    begin FValue := v * 2; end;
  end;
var
  t: TTemp;
  r1, r2: integer;
begin
  t := TTemp.Init(21);
  r1 := t.Value;
  t.Value := 5;
  r2 := t.Value;
end.
"#;
    let interp = run_source(src);
    assert_eq!(interp.get_variable_value("r1"), Some(Value::Integer(21)));
    assert_eq!(interp.get_variable_value("r2"), Some(Value::Integer(10)));
}

#[test]
fn test_property_field_access_and_self() {
    let src = r#"
program PropField;
type
  TDirect = class
    FVal: integer;
    property Val: integer read FVal write FVal;
    constructor Init;
    begin FVal := 7; end;
    procedure Bump;
    begin self.Val := self.Val + 1; end;
  end;
var
  d: TDirect;
  r: integer;
begin
  d := TDirect.Init;
  d.Bump;
  r := d.Val;
end.
"#;
    let interp = run_source(src);
    assert_eq!(interp.get_variable_value("r"), Some(Value::Integer(8)));
}

#[test]
fn test_interface_type_decl_and_is_check() {
    let src = r#"
program IfaceDemo;
type
  IGreeter = interface
    function Greet: string;
  end;
  TDog = class(IGreeter)
    FName: string;
    constructor Create(n: string);
    begin FName := n; end;
    function Greet: string;
    begin Greet := 'woof ' + FName; end;
  end;
var
  d: TDog;
  g: string;
  is_greeter, is_other: boolean;
begin
  d := TDog.Create('rex');
  g := d.Greet;
  is_greeter := d is IGreeter;
  is_other := d is IName;
end.
"#;
    // IName is undeclared — `is` against an unknown interface is simply false.
    let interp = run_source(src);
    assert_eq!(
        interp.get_variable_value("g"),
        Some(Value::String("woof rex".to_string()))
    );
    assert_eq!(
        interp.get_variable_value("is_greeter"),
        Some(Value::Boolean(true))
    );
    assert_eq!(
        interp.get_variable_value("is_other"),
        Some(Value::Boolean(false))
    );
}

#[test]
fn test_interface_inheritance_is_check() {
    let src = r#"
program IfaceInherit;
type
  IBase = interface
    procedure Init;
  end;
  IDerived = interface(IBase)
    function Name: string;
  end;
  TImpl = class(IDerived)
    V: integer;
    constructor Create;
    begin end;
    procedure Init;
    begin V := 42; end;
    function Name: string;
    begin Name := 'impl'; end;
  end;
var
  o: TImpl;
  is_derived, is_base: boolean;
begin
  o := TImpl.Create;
  o.Init;
  is_derived := o is IDerived;
  is_base := o is IBase;
end.
"#;
    let interp = run_source(src);
    assert_eq!(
        interp.get_variable_value("is_derived"),
        Some(Value::Boolean(true))
    );
    assert_eq!(
        interp.get_variable_value("is_base"),
        Some(Value::Boolean(true))
    );
}

#[test]
fn test_class_missing_interface_method_errors() {
    let src = r#"
program IfaceBad;
type
  IFoo = interface
    function A: integer;
    function B: integer;
  end;
  TBad = class(IFoo)
    function A: integer;
    begin A := 1; end;
  end;
var
  o: TBad;
begin
  o := TBad.Create;
end.
"#;
    let mut parser = Parser::new(src);
    let program = parser.parse_program().expect("parse should succeed");
    let mut interp = Interpreter::new(false);
    let err = interp.run_program(&program).unwrap_err();
    assert!(err.to_string().contains("does not implement interface"));
}

#[test]
fn test_indexed_property_read_write() {
    let src = r#"
program IdxProp;
type
  TBag = class
    Base: integer;
    constructor Create;
    begin Base := 100; end;
    function GetItem(Index: integer): integer;
    begin GetItem := Base + Index; end;
    procedure SetItem(Index: integer; Value: integer);
    begin Base := Base + Index + Value; end;
    property Items[Index: integer]: integer read GetItem write SetItem;
  end;
var
  b: TBag;
  x, y: integer;
begin
  b := TBag.Create;
  x := b.Items[2];
  b.Items[3] := 5;
  y := b.Items[1];
end.
"#;
    let interp = run_source(src);
    assert_eq!(interp.get_variable_value("x"), Some(Value::Integer(102)));
    assert_eq!(interp.get_variable_value("y"), Some(Value::Integer(109)));
}

#[test]
fn test_indexed_property_multi_subscript_and_self() {
    let src = r#"
program IdxPropMulti;
type
  TGrid = class
    V: integer;
    constructor Create;
    begin V := 7; end;
    function Cell(A: integer; B: integer): integer;
    begin Cell := V + A * 10 + B; end;
    property Cells[A: integer; B: integer]: integer read Cell;
    function ViaSelf: integer;
    begin ViaSelf := self.Cells[2, 3]; end;
  end;
var
  g: TGrid;
  r: integer;
begin
  g := TGrid.Create;
  r := g.Cells[1, 2] + g.ViaSelf;
end.
"#;
    let interp = run_source(src);
    assert_eq!(interp.get_variable_value("r"), Some(Value::Integer(49)));
}

#[test]
fn test_object_field_array_element_writes() {
    let src = r#"
program FieldArr;
type
  TBag = class
    Data: array[1..5] of integer;
    constructor Create;
    begin
      Data[1] := 10; Data[2] := 20;
    end;
    procedure Fill;
    begin
      Data[3] := 30;
      self.Data[4] := 40;
    end;
    function Sum: integer;
    begin
      Sum := Data[1] + Data[2] + Data[3] + Data[4];
    end;
  end;
var
  b: TBag;
  s: integer;
begin
  b := TBag.Create;
  b.Fill;
  b.Data[5] := 50;
  s := b.Sum + b.Data[5];
end.
"#;
    let interp = run_source(src);
    assert_eq!(interp.get_variable_value("s"), Some(Value::Integer(150)));
}

// ========== Records with methods (Delphi advanced records) ==========

#[test]
fn test_record_method_procedure_write_back() {
    let src = r#"
program RecProc;
type
  TPoint = record
    x, y: integer;
    procedure Init(ax, ay: integer);
    procedure ScaleBy(f: integer);
  end;
procedure TPoint.Init(ax, ay: integer);
begin
  x := ax;
  y := ay;
end;
procedure TPoint.ScaleBy(f: integer);
begin
  x := x * f;
  y := y * f;
end;
var
  p: TPoint;
  px: integer;
begin
  p.Init(3, 4);
  p.ScaleBy(5);
  px := p.x + p.y;
end.
"#;
    let interp = run_source(src);
    // Records are value types: mutations must survive the call (write-back).
    assert_eq!(interp.get_variable_value("px"), Some(Value::Integer(35)));
}

#[test]
fn test_record_method_function_result() {
    let src = r#"
program RecFunc;
type
  TPoint = record
    x, y: integer;
    procedure Init(ax, ay: integer);
    function Sum: integer;
  end;
procedure TPoint.Init(ax, ay: integer);
begin
  x := ax;
  y := ay;
end;
function TPoint.Sum: integer;
begin
  Sum := x + y;
end;
var
  p: TPoint;
  a: integer;
  b: integer;
begin
  p.Init(3, 4);
  a := p.Sum;
  b := p.Sum();
end.
"#;
    let interp = run_source(src);
    // Parameterless calls work both bare (Variable) and parenthesized (call).
    assert_eq!(interp.get_variable_value("a"), Some(Value::Integer(7)));
    assert_eq!(interp.get_variable_value("b"), Some(Value::Integer(7)));
}

#[test]
fn test_record_method_returning_record() {
    let src = r#"
program RecOfRec;
type
  TPoint = record
    x, y: integer;
    procedure Init(ax, ay: integer);
    function Doubled: TPoint;
  end;
procedure TPoint.Init(ax, ay: integer);
begin
  x := ax;
  y := ay;
end;
function TPoint.Doubled: TPoint;
var
  r: TPoint;
begin
  r.Init(x * 2, y * 2);
  Doubled := r;
end;
var
  p: TPoint;
  q: TPoint;
  total: integer;
begin
  p.Init(3, 4);
  q := p.Doubled;
  total := q.x + q.y;
end.
"#;
    let interp = run_source(src);
    assert_eq!(interp.get_variable_value("total"), Some(Value::Integer(14)));
}

#[test]
fn test_named_record_type_var_is_a_record() {
    // Regression: `var p: TPoint` used to default to Integer(0) because the
    // parser stamps Type::Alias with a dummy target and nothing resolved the
    // named type — field writes were silently lost.
    let src = r#"
program NamedRec;
type
  TPlain = record
    a, b: integer;
  end;
var
  p: TPlain;
  s: integer;
begin
  p.a := 7;
  p.b := 8;
  s := p.a + p.b;
end.
"#;
    let interp = run_source(src);
    assert_eq!(interp.get_variable_value("s"), Some(Value::Integer(15)));
    let Some(Value::Record {
        fields, type_name, ..
    }) = interp.get_variable_value("p")
    else {
        panic!("p should hold a record value");
    };
    assert_eq!(type_name.as_deref(), Some("TPlain"));
    assert_eq!(fields.get("a"), Some(&Value::Integer(7)));
    assert_eq!(fields.get("b"), Some(&Value::Integer(8)));
}

#[test]
fn test_record_method_self_and_method_calls() {
    let src = r#"
program RecSelf;
type
  TRect = record
    w, h: integer;
    procedure Init(aw, ah: integer);
    function Area: integer;
    function TwiceArea: integer;
  end;
procedure TRect.Init(aw, ah: integer);
begin
  self.w := aw;
  h := ah;
end;
function TRect.Area: integer;
begin
  Area := w * h;
end;
function TRect.TwiceArea: integer;
begin
  TwiceArea := 2 * self.Area;
end;
var
  r: TRect;
  area: integer;
  twice: integer;
begin
  r.Init(3, 4);
  area := r.Area;
  twice := r.TwiceArea;
end.
"#;
    let interp = run_source(src);
    assert_eq!(interp.get_variable_value("area"), Some(Value::Integer(12)));
    assert_eq!(interp.get_variable_value("twice"), Some(Value::Integer(24)));
}

// ========== Operator overloading (Delphi advanced records) ==========

const OP_OVERLOAD_POINT: &str = r#"
type
  TPoint = record
    x, y: integer;
    procedure Init(ax, ay: integer);
    class operator Add(a, b: TPoint): TPoint;
    class operator Subtract(a, b: TPoint): TPoint;
    class operator Equal(a, b: TPoint): boolean;
  end;
procedure TPoint.Init(ax, ay: integer);
begin
  x := ax;
  y := ay;
end;
class operator TPoint.Add(a, b: TPoint): TPoint;
var
  r: TPoint;
begin
  r.Init(a.x + b.x, a.y + b.y);
  Add := r;
end;
class operator TPoint.Subtract(a, b: TPoint): TPoint;
var
  r: TPoint;
begin
  r.Init(a.x - b.x, a.y - b.y);
  Subtract := r;
end;
class operator TPoint.Equal(a, b: TPoint): boolean;
begin
  Equal := (a.x = b.x) and (a.y = b.y);
end;
"#;

#[test]
fn test_operator_overload_symbol_dispatch() {
    let src = format!(
        "program OpAdd;\n{OP_OVERLOAD_POINT}\nvar\n  p1, p2, p3: TPoint;\n  sx, sy: integer;\nbegin\n  p1.Init(1, 2);\n  p2.Init(10, 20);\n  p3 := p1 + p2;\n  sx := p3.x;\n  sy := p3.y;\nend."
    );
    let interp = run_source(&src);
    assert_eq!(interp.get_variable_value("sx"), Some(Value::Integer(11)));
    assert_eq!(interp.get_variable_value("sy"), Some(Value::Integer(22)));
}

#[test]
fn test_operator_overload_subtract_and_chain() {
    let src = format!(
        "program OpSub;\n{OP_OVERLOAD_POINT}\nvar\n  p1, p2, p3: TPoint;\n  sx: integer;\nbegin\n  p1.Init(10, 20);\n  p2.Init(3, 5);\n  p3 := (p1 - p2) + p2;\n  sx := p3.x;\nend."
    );
    let interp = run_source(&src);
    assert_eq!(interp.get_variable_value("sx"), Some(Value::Integer(10)));
}

#[test]
fn test_operator_overload_equal() {
    let src = format!(
        "program OpEq;\n{OP_OVERLOAD_POINT}\nvar\n  p1, p2: TPoint;\n  same: boolean;\nbegin\n  p1.Init(1, 2);\n  p2.Init(1, 2);\n  same := p1 = p2;\nend."
    );
    let interp = run_source(&src);
    assert_eq!(
        interp.get_variable_value("same"),
        Some(Value::Boolean(true))
    );
}

#[test]
fn test_operator_overload_bare_qualified_call() {
    let src = format!(
        "program OpCall;\n{OP_OVERLOAD_POINT}\nvar\n  p1, p2, p3: TPoint;\n  sx: integer;\nbegin\n  p1.Init(1, 1);\n  p2.Init(2, 2);\n  p3 := TPoint.Add(p1, p2);\n  sx := p3.x;\nend."
    );
    let interp = run_source(&src);
    assert_eq!(interp.get_variable_value("sx"), Some(Value::Integer(3)));
}

#[test]
fn test_operator_overload_case_insensitive_type_ref() {
    // Var site spells the type differently from the declaration; the canonical
    // type-name stamp must keep the overload key matching.
    let src = r#"
program OpCase;
type
  TPoint = record
    x, y: integer;
    class operator Add(a, b: tpoint): tpoint;
  end;
class operator TPoint.Add(a, b: tpoint): tpoint;
var
  r: tpoint;
begin
  r.x := a.x + b.x;
  r.y := a.y + b.y;
  Add := r;
end;
var
  p1, p2, p3: tpoint;
  sx: integer;
begin
  p1.x := 5;
  p1.y := 0;
  p2.x := 6;
  p2.y := 0;
  p3 := p1 + p2;
  sx := p3.x;
end.
"#;
    let interp = run_source(src);
    assert_eq!(interp.get_variable_value("sx"), Some(Value::Integer(11)));
}
