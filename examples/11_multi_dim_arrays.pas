{ Example 11: Multi-dimensional arrays }
program MultiDimArrays;
var
  matrix: array[1..3, 1..3] of integer;
  cube: array[1..2, 1..2, 1..2] of integer;
  i, j, k: integer;
  sum: integer;
begin
  writeln('=== 2D Matrix ===');
  { Fill a 3x3 matrix with row*10 + col values, using FPC-style comma indexing }
  for i := 1 to 3 do
    for j := 1 to 3 do
      matrix[i, j] := i * 10 + j;

  { Sum all entries }
  sum := 0;
  for i := 1 to 3 do
    for j := 1 to 3 do
      sum := sum + matrix[i, j];
  writeln('Sum of 3x3 matrix: ', sum);

  { Spot-check specific cells }
  writeln('matrix[2, 2] = ', matrix[2, 2]);
  writeln('matrix[3, 1] = ', matrix[3, 1]);

  writeln;
  writeln('=== 3D Cube ===');
  { Fill a 2x2x2 cube with i*100 + j*10 + k }
  for i := 1 to 2 do
    for j := 1 to 2 do
      for k := 1 to 2 do
        cube[i, j, k] := i * 100 + j * 10 + k;

  sum := 0;
  for i := 1 to 2 do
    for j := 1 to 2 do
      for k := 1 to 2 do
        sum := sum + cube[i, j, k];
  writeln('Sum of 2x2x2 cube: ', sum);
  writeln('cube[2, 2, 2] = ', cube[2, 2, 2]);

  writeln;
  writeln('Done.');
end.