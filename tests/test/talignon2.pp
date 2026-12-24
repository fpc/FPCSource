{ $A+ and $ALIGN ON mean an alignment of 4 bytes in the other modes }
program talignon2;

{$mode objfpc}

type
{$A+}
  TPlus = record
    B: Byte;
    I: Int64;
  end;
{$A1}
{$ALIGN ON}
  TOn = record
    B: Byte;
    I: Int64;
  end;

begin
  if SizeOf(TPlus)<>12 then
    Halt(1);
  if SizeOf(TOn)<>12 then
    Halt(2);
  WriteLn('ok');
end.
