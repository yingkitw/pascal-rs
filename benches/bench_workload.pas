program BenchWorkload;
{ Deterministic interpreter benchmark workload — exercises the classic
  tree-walker hot paths: variable lookup (scope chain), integer arithmetic,
  comparisons, user function calls (recursion + loop-heavy), array
  read/write, string building, and builtins (length/copy).
  Output is a fixed checksum; used to baseline and compare interpreter
  optimizations (same value before/after == no behavior change). }
var
  i, j, total: integer;
  arr: array[1..64] of integer;
  s: string;

function sumto(n: integer): integer;
var
  k, acc: integer;
begin
  acc := 0;
  for k := 1 to n do
    acc := acc + k;
  sumto := acc
end;

function fib(n: integer): integer;
begin
  if n < 2 then
    fib := n
  else
    fib := fib(n - 1) + fib(n - 2)
end;

begin
  total := 0;
  for i := 1 to 600 do
  begin
    total := total + fib(16);
    total := total + sumto(150);
    for j := 1 to 64 do
      arr[j] := (i * j) mod 1000;
    for j := 1 to 64 do
      total := total + arr[j]
  end;
  s := '';
  for i := 1 to 200 do
    s := s + 'ab';
  total := total + length(s);
  writeln(total);
  writeln(copy(s, 1, 4))
end.
