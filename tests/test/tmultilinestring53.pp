{ %fail }
// Backticks before the 7 closing quotes of a multiline string
{$mode objfpc}
var
  s : string;
begin
  s:=
  '''''''
  a
`````````````````````````'''''''
;
  writeln(s);
end.
