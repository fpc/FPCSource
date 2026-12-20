{ %fail }
// Empty multiline string with 3 quotes
{$mode objfpc}
var
  s : string;
begin
  s:=
'''
'''
;
  writeln(s);
end.
