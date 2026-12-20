{ %fail }
// Empty multiline string with 5 quotes
{$mode objfpc}
var
  s : string;
begin
  s:=
'''''
'''''
;
  writeln(s);
end.
