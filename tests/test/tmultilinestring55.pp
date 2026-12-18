{ %fail }
// Backtick between the opening quotes of a multiline string
{$mode objfpc}
var
  s : string;
begin
  s:=
 '`''
 a
 '''
;
  writeln(s);
end.
