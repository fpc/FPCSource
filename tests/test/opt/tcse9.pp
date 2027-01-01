{ %opt=-O2 }

{ A constant that is a divisor and is used a second time. On arm, a constant
  that is not cheap to load was put into a register for both, and the division
  was lost. }

{$mode objfpc}

procedure Check(Nr: LongInt; Got, Want: Int64);
begin
  if Got<>Want then
    begin
      writeln('row ',Nr,': ',Got,' instead of ',Want);
      halt(Nr);
    end;
end;

function DivMul(X: LongInt): LongInt;
begin
  Result:=X div 1000000*1000000;
end;

function SubMod(X: LongInt): LongInt;
begin
  Result:=X-X mod 1000000;
end;

function AddDiv(X: LongInt): LongInt;
begin
  Result:=(X+1000000) div 1000000;
end;

function DivDiv(X, Y: LongInt): LongInt;
begin
  Result:=X div 1000000+Y div 1000000;
end;

function DivMulNegative(X: LongInt): LongInt;
begin
  Result:=X div -1000000*-1000000;
end;

function DivMulCardinal(X: Cardinal): Cardinal;
begin
  Result:=X div Cardinal(1000000)*Cardinal(1000000);
end;

function DivTwice(X: LongInt): LongInt;
begin
  Result:=(X+1000003) div 1000003 div 7 + X div 1000003;
end;

{ the constant is worth a register without the division, too }
function AddAddDiv(X, Y, Z: LongInt): LongInt;
begin
  Result:=(X xor 1000000)+(Y and 1000000)+Z div 1000000;
end;

function ModMod(X, Y: LongInt): LongInt;
begin
  Result:=X mod 1000000+Y mod 1000000;
end;

{ a product with 64 bits and one with 32 bits }
function TwoWidths(X, Y: LongInt): Int64;
begin
  Result:=Int64(X)*Y+LongInt(X*Y);
end;

function TwoWidthsCardinal(X, Y: Cardinal): QWord;
begin
  Result:=Cardinal(X*Y)+QWord(X)*Y;
end;

begin
  Check(1,DivMul(123456789),123000000);
  Check(2,DivMul(-123456789),-123000000);
  Check(3,SubMod(123456789),123000000);
  Check(4,AddDiv(123456789),124);
  Check(5,DivDiv(123456789,7654321),130);
  Check(6,DivMulNegative(123456789),123000000);
  Check(7,DivMulCardinal(4123456789),4123000000);
  Check(8,DivTwice(123456789),140);
  Check(9,AddAddDiv(1,1000001,123456789),2000124);
  Check(10,ModMod(123456789,7654321),1111110);
  Check(11,TwoWidths(100000,100000),11410065408);
  Check(12,TwoWidths(-100000,100000),-11410065408);
  Check(13,TwoWidthsCardinal(100000,100000),11410065408);
  writeln('ok');
end.
