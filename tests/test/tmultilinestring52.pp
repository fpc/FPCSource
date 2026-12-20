{ %fail }
// Backticks before the 5 closing quotes of a multiline string
{$mode objfpc}
var
  s : string;
begin
  s:=
   '''''
   a
  ``'''''
;
  writeln(s);
end.
