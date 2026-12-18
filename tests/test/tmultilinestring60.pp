{ %fail }
// Multiline string in a UTF-8 source with text before the closing quotes
{$mode objfpc}
{$codepage utf8}
var
  s : unicodestring;
begin
  s:=
  '''
  à
  é''';
  writeln(s);
end.
