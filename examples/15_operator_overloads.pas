{ Example 15: Operator overloading on records (Delphi advanced records) }
{ Demonstrates `class operator` signatures inside record declarations,
  qualified implementation heads (`class operator TPoint.Add(...)`),
  symbol dispatch (`p1 + p2`, `p1 = p2`), and bare qualified calls
  (`TPoint.Add(p1, p2)`). }
program OperatorOverloads;

type
  TPoint = record
    X, Y: integer;
    procedure Init(AX, AY: integer);
    class operator Add(A, B: TPoint): TPoint;
    class operator Subtract(A, B: TPoint): TPoint;
    class operator Equal(A, B: TPoint): boolean;
  end;

procedure TPoint.Init(AX, AY: integer);
begin
  X := AX;
  Y := AY;
end;

class operator TPoint.Add(A, B: TPoint): TPoint;
var
  R: TPoint;
begin
  R.Init(A.X + B.X, A.Y + B.Y);
  Add := R;
end;

class operator TPoint.Subtract(A, B: TPoint): TPoint;
var
  R: TPoint;
begin
  R.Init(A.X - B.X, A.Y - B.Y);
  Subtract := R;
end;

class operator TPoint.Equal(A, B: TPoint): boolean;
begin
  Equal := (A.X = B.X) and (A.Y = B.Y);
end;

var
  P1, P2, P3: TPoint;
  Same: boolean;
begin
  P1.Init(1, 2);
  P2.Init(10, 20);

  { Symbol dispatch through the overloads }
  P3 := P1 + P2;
  writeln('P3 = ', P3.X, ',', P3.Y);

  P3 := P3 - P1;
  writeln('after subtract: ', P3.X, ',', P3.Y);

  { Comparison overload }
  Same := P1 = P1;
  writeln('P1 = P1: ', Same);

  { Bare qualified call on the type name }
  P3 := TPoint.Add(P1, P2);
  writeln('qualified add: ', P3.X, ',', P3.Y);
end.
