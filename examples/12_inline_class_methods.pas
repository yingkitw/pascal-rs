{ Example 12: Object Pascal class with inline method bodies }
{ Demonstrates that the parser accepts inline method bodies inside class
  declarations. Method invocation (obj.Method()) is not yet implemented in
  the interpreter — see TODO.md "Future Work > Language Features > Inline
  class method bodies in parser with lambda capture" and the "Wiring &
  ergonomics" note about interpreter method dispatch. }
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
      Width := w;
      Height := h;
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
begin
  writeln('Classes parsed with inline method bodies.');
  writeln('Method invocation requires interpreter support — see TODO.md.');
end.