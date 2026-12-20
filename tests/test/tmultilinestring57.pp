{ %fail }
// Spaces after the opening quotes of a multiline string
{$mode objfpc}
var
  s : string;
begin
  s:=
  '''        
  c
  '''
;
  writeln(s);
end.
