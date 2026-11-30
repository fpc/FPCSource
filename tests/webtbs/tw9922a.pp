{ %FAIL }
{ TP and Delphi mode keep the limit of 256 set elements, so there are no sets of WideChar }
{$mode delphi}
program tw9922a;

const
  N: WideChar = #0;
var
  p: PWideChar;
  w: WideChar;
begin
  p := @w;
  if p^ in [N] then
    writeln;
end.
