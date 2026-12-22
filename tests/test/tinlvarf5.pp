{ %FAIL }
{ %EXPECTMSGS=6039 }
{ a jump past the declaration of a managed inline variable }
program tinlvarf5;

{$mode delphi}
{$modeswitch inlinevars}
{$goto on}

label
  L;
begin
  if ParamCount = 0 then
    goto L;
  var S: string := 'a';
L:
  S := 'b';
end.