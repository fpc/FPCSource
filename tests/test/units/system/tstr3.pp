{ %OPT=-O3 }

program tstr3;

type
  veryshortstring = string[3];
  t866 = type AnsiString(866);

var
  TestStr: veryshortstring;
  s866: t866;
  s: AnsiString;

begin
  Str(-12:4, TestStr);
  if TestStr <> ' -1' then
    Halt(1);

  { folding Str with a constant must keep the code page of the destination, see also tcpstr14 }
  Str(123, s866);
  if StringCodePage(s866) <> 866 then
    Halt(2);
  if s866 <> '123' then
    Halt(3);

  { a single character is folded into a char constant }
  Str(5, s866);
  if StringCodePage(s866) <> 866 then
    Halt(4);
  if s866 <> '5' then
    Halt(5);

  Str(-12:4, s866);
  if StringCodePage(s866) <> 866 then
    Halt(6);
  if s866 <> ' -12' then
    Halt(7);

  { default code page }
  Str(123, s);
  if StringCodePage(s) <> DefaultSystemCodePage then
    Halt(8);
  if s <> '123' then
    Halt(9);

  WriteLn('ok');
end.
