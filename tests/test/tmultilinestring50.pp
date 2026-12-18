{ %fail }
// Spaces and backticks after the 7 opening quotes of a multiline string
{$mode objfpc}
var
  s : string;
begin
  s:=
  '''''''    ``````````````````````````````````````
  a
  '''''''
;
  writeln(s);
end.
