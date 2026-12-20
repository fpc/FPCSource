{ %fail }
// Empty multiline string opened with 3 quotes, closed by a line with 4 quotes
{$mode objfpc}
var
  s : string;
begin
  s:=
 '''
 ''''
;
  writeln(s);
end.
