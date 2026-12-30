{ %fail }
{ %expectmsgs=6039 }

{ a jump back over the declaration of a managed inline constant }
program tinlvarf62;

{$mode delphi}
{$modeswitch inlinevars}
{$goto on}

label
  L;
begin
L:
  const S: string = ParamStr(1);
  if S = 'b' then
    goto L;
end.
