{$codepage utf8}
{ outside TP and Delphi mode, a set constructor with a WideChar element is a set
  of WideChar, so no compile-time conversion of the WideChar to AnsiChar is needed
  (in Delphi mode, this fails to compile, see tw6451a.pp and tw6451b.pp) }
{$mode objfpc}
program tw9922b;

var
  a: char;
  w: widechar;
begin
  a:='a';
  w:='é';
  if not(a in ['é', 'a']) then
    halt(1);
  if not(a in ['a', 'é']) then
    halt(2);
  if a in ['é'] then
    halt(3);
  if not(w in ['é', 'a']) then
    halt(4);
  if w in ['a'..'z'] then
    halt(5);
  writeln('ok');
end.
