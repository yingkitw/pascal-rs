{ Example 12: Object Pascal class with inline method bodies }
{ Demonstrates interpreter dispatch for inline class method bodies:
  constructors invoked via the class name, instance method calls,
  unqualified field access, and `self.` explicit access. }
program InlineClassMethods;

type
  TCounter = class
    Value: integer;
    constructor Init;
    begin
      Value := 0;
    end;
    procedure Increment;
    begin
      Value := Value + 1;
    end;
    function Current: integer;
    begin
      Current := Value;
    end;
    procedure Add(n: integer);
    begin
      Value := Value + n;
    end;
  end;

  TRect = class
    Width, Height: integer;
    constructor Create(w, h: integer);
    begin
      self.Width := w;
      self.Height := h;
    end;
    function Area: integer;
    begin
      Area := Width * Height;
    end;
    function IsSquare: boolean;
    begin
      IsSquare := Width = Height;
    end;
  end;

var
  c: TCounter;
  r: TRect;
begin
  c := TCounter.Init;
  c.Increment;
  c.Increment;
  c.Add(3);
  writeln('counter = ', c.Current);

  r := TRect.Create(4, 4);
  writeln('area = ', r.Area, ', square = ', r.IsSquare);
end.
