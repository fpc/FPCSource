{ %fail }
{ %expectmsgs=6039 }

{ a jump out of a for-in loop with a managed inline loop variable }
program tinlvarf64;

{$mode delphi}
{$modeswitch inlinevars}
{$goto on}

label
  L;
var
  A: array[0..1] of string;
begin
  for var S in A do
    if S = 'b' then
      goto L;
L:
  Writeln;
end.
