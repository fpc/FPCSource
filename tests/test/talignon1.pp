{ $A+ and $ALIGN ON mean the same as $A8 in the Delphi modes, as in Delphi, also
  after another alignment was set. Of two directives beside each other, the
  second one counts. }
program talignon1;

{$mode delphi}

type
{$A4}
  TFour = record
    B: Byte;
    I: Int64;
  end;
{$A+}
  TPlus = record
    B: Byte;
    I: Int64;
  end;
{$A2}
  TTwo = record
    B: Byte;
    I: Int64;
  end;
{$ALIGN ON}
  TOn = record
    B: Byte;
    I: Int64;
  end;
  TOnTail = record
    I: Int64;
    B: Byte;
  end;
{$A-}
  TMinus = record
    B: Byte;
    I: Int64;
  end;
{$A8}
  TEight = record
    B: Byte;
    I: Int64;
  end;
  TEightTail = record
    I: Int64;
    B: Byte;
  end;
{$ALIGN OFF}
  TOff = record
    B: Byte;
    I: Int64;
  end;
{$A+}{$A4}
  TPlusFour = record
    B: Byte;
    I: Int64;
  end;
{$A4}{$A+}
  TFourPlus = record
    B: Byte;
    I: Int64;
  end;
{$A+}{$ALIGN OFF}
  TPlusOff = record
    B: Byte;
    I: Int64;
  end;
{$A-}{$ALIGN 8}
  TMinusEight = record
    B: Byte;
    I: Int64;
  end;
{$push}{$ALIGN 1}{$pop}
  TPopped = record
    B: Byte;
    I: Int64;
  end;

var
  Plus: TPlus;
  Eight: TEight;
begin
  if SizeOf(TPlus) <> SizeOf(TEight) then
    Halt(1);
  if PtrUInt(@Plus.I) - PtrUInt(@Plus) <> PtrUInt(@Eight.I) - PtrUInt(@Eight) then
    Halt(2);
  if SizeOf(TOn) <> SizeOf(TEight) then
    Halt(3);
  if SizeOf(TOnTail) <> SizeOf(TEightTail) then
    Halt(4);
  if (SizeOf(TMinus) <> 9) or (SizeOf(TOff) <> 9) then
    Halt(5);
  if SizeOf(TTwo) <> 10 then
    Halt(6);
  if SizeOf(TPlusFour) <> SizeOf(TFour) then
    Halt(7);
  if SizeOf(TFourPlus) <> SizeOf(TEight) then
    Halt(8);
  if SizeOf(TPlusOff) <> 9 then
    Halt(9);
  if SizeOf(TMinusEight) <> SizeOf(TEight) then
    Halt(10);
  if SizeOf(TPopped) <> SizeOf(TEight) then
    Halt(11);
  WriteLn('ok ', SizeOf(TFour), ' ', SizeOf(TPlus));
end.
