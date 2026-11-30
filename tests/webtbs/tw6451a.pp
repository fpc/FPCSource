{ %fail }
{$codepage utf8}
{ outside TP and Delphi mode, this is a set of WideChar, see tw9922b.pp }
{$mode delphi}

var
  a: char;
begin
  a:='a';
  { can't convert widechar to char, because don't know what }
  { encoding to use at compile-time                         }
  if a in ['é', 'a'] then ;
end.
