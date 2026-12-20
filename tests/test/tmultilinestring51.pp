{ %fail }
// Backtick before the 3 closing quotes of a multiline string
{$mode objfpc}
var
  s : string;
begin
  s:=
 '''
 a
`'''
;
  writeln(s);
end.
