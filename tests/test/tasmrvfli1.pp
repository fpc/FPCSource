{ %cpu=riscv64 }
{ fli with each of its 32 values, and real numbers as data; GNU as 2.41 or
  newer is needed }
program tasmrvfli1;

procedure Singles; assembler; nostackframe;
asm
  fli.s fa0,-1.0
  fli.s fa0,min
  fli.s fa0,1.52587890625e-05
  fli.s fa0,3.0517578125E-5
  fli.s fa0,0.00390625
  fli.s fa0,0.0078125
  fli.s fa0,0.0625
  fli.s fa0,0.125
  fli.s fa0,0.25
  fli.s fa0,0.3125
  fli.s fa0,0.375
  fli.s fa0,0.4375
  fli.s fa0,0.5
  fli.s fa0,0.625
  fli.s fa0,0.75
  fli.s fa0,0.875
  fli.s fa0,1.0
  fli.s fa0,1.25
  fli.s fa0,1.5
  fli.s fa0,1.75
  fli.s fa0,2.0
  fli.s fa0,2.5
  fli.s fa0,3.0
  fli.s fa0,4.0
  fli.s fa0,8.0
  fli.s fa0,16.0
  fli.s fa0,128.0
  fli.s fa0,256.0
  fli.s fa0,32768.0
  fli.s fa0,65536.0
  fli.s fa0,inf
  fli.s fa0,nan
end;

procedure Others; assembler; nostackframe;
asm
  fli.d fa1,0.5
  fli.h fa2,-1.0
  fli.q ft0,2.5
  fli.s fa0,- 1
  fli.s fa0,1e0
  fli.s fa0,16
  .single 1.5
  .double -0.25
end;

const
  OtherCodes: array[0..8] of LongWord = (
    $f2100053 or (12 shl 15) or (11 shl 7),
    $f4100053 or (12 shl 7),
    $f6100053 or (21 shl 15),
    $f0100053 or (10 shl 7),
    $f0100053 or (16 shl 15) or (10 shl 7),
    $f0100053 or (25 shl 15) or (10 shl 7),
    $3fc00000,
    $00000000,$bfd00000);

var
  I: LongInt;
begin
  for I:=0 to 31 do
    if PLongWord(@Singles)[I]<>($f0100053 or (LongWord(I) shl 15) or (10 shl 7)) then
      begin
        WriteLn('value ',I,': ',HexStr(PLongWord(@Singles)[I],8));
        Halt(1);
      end;
  for I:=0 to High(OtherCodes) do
    if PLongWord(@Others)[I]<>OtherCodes[I] then
      begin
        WriteLn('line ',I,': ',HexStr(PLongWord(@Others)[I],8));
        Halt(2);
      end;
  WriteLn('ok');
end.
