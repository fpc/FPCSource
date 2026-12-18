{ %fail }
// Space between the opening quotes of a multiline string
{$mode objfpc}
var
  s : string;
begin
  s:=
   ' ''
   b
   '''
;
  writeln(s);
end.
