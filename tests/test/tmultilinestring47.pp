{ %fail }
// Multiline string with 7 quotes is not closed by 3 quotes after backticks and quotes
{$mode objfpc}
var
  s : string;
begin
  s:=
  '''''''
````````````````````'`'`'`'`'`'`'`'`'`'`'`'`'`'`'`'`'`'`'`'`'`'`'''
;
  writeln(s);
end.
