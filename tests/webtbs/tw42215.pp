{ float64_is_signaling_nan detects every signaling NaN payload, issue #42215 }
program tw42215;

{$mode objfpc}{$h+}

uses
  softfpu;


// Halts with aCode when float64_is_signaling_nan of aHigh:aLow is not aExpected
procedure Check(aCode: Integer; aHigh, aLow: LongWord; aExpected: flag);

var
  lValue: float64;

begin
  lValue.high:=aHigh;
  lValue.low:=aLow;
  if float64_is_signaling_nan(lValue)<>aExpected then
    begin
    writeln('Failed: high=',HexStr(aHigh,8),' low=',HexStr(aLow,8),' expected ',aExpected);
    halt(aCode);
    end;
end;


var
  lBit: Integer;
  lSign: LongWord;

begin
  for lSign:=0 to 1 do
    begin
    for lBit:=0 to 31 do
      Check(1,$7FF00000 or (lSign shl 31),LongWord(1) shl lBit,1);
    for lBit:=0 to 18 do
      Check(2,$7FF00000 or (lSign shl 31) or (LongWord(1) shl lBit),0,1);
    Check(3,$7FF00000 or (lSign shl 31),0,0);
    Check(4,$7FF80000 or (lSign shl 31),0,0);
    Check(5,$7FF80000 or (lSign shl 31),2,0);
    Check(6,$3FF00000 or (lSign shl 31),2,0);
    end;
  writeln('ok');
end.
