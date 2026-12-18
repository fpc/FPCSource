{ %fail }
// Backtick after the 3 opening quotes of a multiline string
{$mode objfpc}
var
  s : string;
begin
  s:=
 '''`
 a
 '''
;
  writeln(s);
end.
