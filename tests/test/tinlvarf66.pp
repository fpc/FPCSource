{ %fail }
{ %expectmsgs=6039 }

{ a jump out of a for loop whose body declares a managed inline variable }
program tinlvarf66;

{$mode delphi}
{$modeswitch inlinevars}
{$goto on}

label
  L;
begin
  for var I := 1 to 3 do
    begin
      var S: string := 'a';
      if I = 2 then
        goto L;
    end;
L:
  Writeln;
end.
