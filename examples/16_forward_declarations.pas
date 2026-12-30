program ForwardDeclarations;

{ Forward declarations — standard Pascal two-pass routine declaration.
  A `forward` stub announces the signature; the real body appears later
  under the same name. This is how mutually recursive routines are
  declared (each needs the other's name before either body exists). }

function IsEven(n: integer): boolean; forward;

function IsOdd(n: integer): boolean;
begin
  if n = 0 then
    IsOdd := false
  else
    IsOdd := IsEven(n - 1);
end;

function IsEven(n: integer): boolean;
begin
  if n = 0 then
    IsEven := true
  else
    IsEven := IsOdd(n - 1);
end;

begin
  writeln('IsEven(10) = ', IsEven(10));
  writeln('IsOdd(7)  = ', IsOdd(7));
  writeln('IsEven(3) = ', IsEven(3));
end.
