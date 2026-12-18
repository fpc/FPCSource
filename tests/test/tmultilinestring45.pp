{ %fail }
// A quote and a space before the closing quotes of a multiline string
{$mode objfpc}
var
  s : string;
begin
  s:=
 '''
 a
 ' ''''
;
  writeln(s);
end.
