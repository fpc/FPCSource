{ %fail }
// Comment after the opening quotes of a multiline string
{$mode objfpc}
var
  s : string;
begin
  s:=
 '''{comment not allowed here}
 a
 '''
;
  writeln(s);
end.
