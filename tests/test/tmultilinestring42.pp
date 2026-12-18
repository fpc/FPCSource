{ %fail }
// Empty multiline string opened with 5 quotes, closed by a line with 7 quotes
{$mode objfpc}
var
  s : string;
begin
  s:=
 '''''
 '''''''
;
  writeln(s);
end.
