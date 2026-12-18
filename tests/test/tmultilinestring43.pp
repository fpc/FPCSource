{ %fail }
// Empty multiline string opened with 7 quotes, closed by a line with 25 quotes
{$mode objfpc}
var
  s : string;
begin
  s:=
  '''''''
  '''''''''''''''''''''''''
;
  writeln(s);
end.
