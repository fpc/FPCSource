{ %fail }
// Multiline string with a line indented with a tab where the closing quotes use spaces
{$mode objfpc}
var
  s : string;
begin
  s:=
  '''
	 a
  ''';
  writeln(s);
end.
