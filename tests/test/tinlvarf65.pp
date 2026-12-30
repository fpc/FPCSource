{ %fail }
{ %expectmsgs=6039 }

{ a jump into a for-in loop with a managed inline loop variable }
program tinlvarf65;

{$mode delphi}
{$modeswitch inlinevars}
{$goto on}

label
  L;
var
  A: array[0..1] of string;
begin
  if ParamCount = 0 then
    goto L;
  for var S in A do
    begin
    L:
      Writeln;
    end;
end.
