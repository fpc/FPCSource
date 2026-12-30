{ %fail }
{ %expectmsgs=6039 }

{ a jump past the declaration of a managed inline constant }
program tinlvarf63;

{$mode delphi}
{$modeswitch inlinevars}
{$goto on}

label
  L;
begin
  if ParamCount = 0 then
    goto L;
  const S: string = ParamStr(1);
L:
  Writeln;
end.
