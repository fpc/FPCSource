{ %fail }
// Multiline string with 5 quotes is not closed by 3 quotes after other text
{$mode objfpc}
var
  s : string;
begin
  s:=
 '''''
 ' ' ' ' '''
;
  writeln(s);
end.
