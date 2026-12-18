{ %fail }
// Multiline string in a UTF-8 source with a line indented with a tab where the closing quotes use spaces
{$mode objfpc}
{$codepage utf8}
var
  s : unicodestring;
begin
  s:=
  '''
	 à
  ''';
  writeln(s);
end.
