{ %FAIL }
{ %EXPECTMSGS=6039 }
{ a jump back over the declaration of a managed inline variable, in an exception handler }
program tinlvarf4;

{$mode delphi}
{$modeswitch inlinevars}
{$goto on}

label
  L;
begin
  try
    raise TObject.Create;
  except
  L:
    var S: string := 'a';
    if S = 'b' then
      goto L;
  end;
end.