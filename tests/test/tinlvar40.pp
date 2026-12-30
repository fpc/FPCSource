{ in mode delphi, where Char is an AnsiChar, Chr gives an AnsiChar }
program tinlvar40;

{$mode delphi}
{$modeswitch inlinevars}

procedure Test;
var
  I: Integer;
begin
  var C1 := Chr(65);
  if (SizeOf(C1) <> SizeOf(AnsiChar)) or (C1 <> 'A') then
    Halt(1);
  I := 200;
  var C2 := Chr(I);
  if (SizeOf(C2) <> SizeOf(AnsiChar)) or (Ord(C2) <> 200) then
    Halt(2);
end;

begin
  Test;
  Writeln('ok');
end.
