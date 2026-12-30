{ Example 14: Records with methods (Delphi advanced records) }
{ Demonstrates method signatures inside record declarations,
  qualified implementation heads (`procedure TPoint.Init(...)`),
  value-type write-back after method calls, parameterless function
  calls without parentheses, and methods returning record values. }
program RecordMethods;

type
  TPoint = record
    X, Y: integer;
    procedure Init(AX, AY: integer);
    procedure ScaleBy(F: integer);
    function Sum: integer;
    function Doubled: TPoint;
  end;

  TPlain = record
    A, B: integer;
  end;

procedure TPoint.Init(AX, AY: integer);
begin
  X := AX;
  Y := AY;
end;

procedure TPoint.ScaleBy(F: integer);
begin
  X := X * F;
  Y := Y * F;
end;

function TPoint.Sum: integer;
begin
  Sum := X + Y;
end;

function TPoint.Doubled: TPoint;
var
  R: TPoint;
begin
  R.Init(X * 2, Y * 2);
  Doubled := R;
end;

var
  P: TPoint;
  Q: TPoint;
  Plain: TPlain;
  Total: integer;
begin
  { Named record types work even without methods }
  Plain.A := 7;
  Plain.B := 8;
  writeln('plain = ', Plain.A, ',', Plain.B);

  { Procedure method: mutations persist (records are value types) }
  P.Init(3, 4);
  writeln('P = ', P.X, ',', P.Y, ', sum = ', P.Sum);

  { Method with parameters }
  P.ScaleBy(5);
  writeln('scaled P = ', P.X, ',', P.Y);

  { Function returning a record }
  Q := P.Doubled;
  Total := Q.Sum;
  writeln('Q = ', Q.X, ',', Q.Y, ', total = ', Total);
end.
