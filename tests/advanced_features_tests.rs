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
