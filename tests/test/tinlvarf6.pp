{ %FAIL }
{ %EXPECTMSGS=6039 }
{ a jump out of a block that declares a managed inline variable }
program tinlvarf6;

{$mode delphi}
{$modeswitch inlinevars}
{$goto on}

label
  L;
begin
  begin
    var S: string := 'a';
    if S = 'a' then
      goto L;
  end;
L:
  Writeln;
end.