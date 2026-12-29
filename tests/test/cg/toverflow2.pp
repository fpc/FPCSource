{ %OPT=-O2 -Cro }
program toverflow2;
{$mode objfpc}{$H+}{$R+}{$Q+}
uses SysUtils;

var
  Checks, Failures: LongInt;

procedure Check(Signed: Boolean; Bits: Integer; Op: Char;
  A, B, Expected: QWord; Overflow: Boolean = False);
var
  A32, B32, R32: LongInt;
  U32, V32, W32: LongWord;
  A64, B64, R64: Int64;
  Actual: QWord;
  Raised: Boolean;
begin
  Inc(Checks);
  Raised := False;
  Actual := 0;
  try
    if Signed then
      if Bits = 32 then
        begin
          A32 := LongInt(A); B32 := LongInt(B);
          case Op of
            '+': R32 := A32 + B32;
            '-': R32 := A32 - B32;
            '*': R32 := A32 * B32;
            'i': begin R32 := A32; Inc(R32, B32); end;
            'd': begin R32 := A32; Dec(R32, B32); end;
            'p': begin R32 := A32; Inc(R32); end;
            'm': begin R32 := A32; Dec(R32); end;
          end;
          Actual := QWord(Int64(R32));
        end
      else
        begin
          A64 := Int64(A); B64 := Int64(B);
          case Op of
            '+': R64 := A64 + B64;
            '-': R64 := A64 - B64;
            '*': R64 := A64 * B64;
            'i': begin R64 := A64; Inc(R64, B64); end;
            'd': begin R64 := A64; Dec(R64, B64); end;
            'p': begin R64 := A64; Inc(R64); end;
            'm': begin R64 := A64; Dec(R64); end;
          end;
          Actual := QWord(R64);
        end
    else if Bits = 32 then
      begin
        U32 := LongWord(A); V32 := LongWord(B);
        case Op of
          '+': W32 := U32 + V32;
          '-': W32 := U32 - V32;
          '*': W32 := U32 * V32;
          'i': begin W32 := U32; Inc(W32, V32); end;
          'd': begin W32 := U32; Dec(W32, V32); end;
          'p': begin W32 := U32; Inc(W32); end;
          'm': begin W32 := U32; Dec(W32); end;
        end;
        Actual := W32;
      end
    else
      case Op of
        '+': Actual := A + B;
        '-': Actual := A - B;
        '*': Actual := A * B;
        'i': begin Actual := A; Inc(Actual, B); end;
        'd': begin Actual := A; Dec(Actual, B); end;
        'p': begin Actual := A; Inc(Actual); end;
        'm': begin Actual := A; Dec(Actual); end;
      end;
  except
    on E: EIntOverflow do Raised := True;
    on E: ERangeError do Raised := True;
  end;
  if (Raised <> Overflow) or (not Raised and (Actual <> Expected)) then
    begin
      Inc(Failures);
      WriteLn('FAIL ', Checks, ': signed=', Signed, ' bits=', Bits,
        ' ', A, Op, B, ' result=', Actual, ' expected=', Expected,
        ' raised=', Raised, ' overflow=', Overflow);
    end;
end;

procedure SignedChecks(Bits: Integer; Lo, Hi: Int64);

  procedure C(Op: Char; A, B, Expected: Int64; Overflow: Boolean = False);
  begin
    Check(True, Bits, Op, QWord(A), QWord(B), QWord(Expected), Overflow);
  end;

begin
  C('+', 0, 0, 0); C('+', 0, 1, 1); C('+', 1, 0, 1);
  C('+', Hi, 0, Hi); C('+', Lo, 0, Lo); C('+', 0, Lo, Lo);
  C('+', Lo, Hi, -1); C('+', -1, 1, 0); C('+', 1, -1, 0);
  C('+', Hi, 1, 0, True); C('+', 1, Hi, 0, True);
  C('+', Lo, -1, 0, True); C('+', -1, Lo, 0, True);
  C('+', Hi, Hi, 0, True); C('+', Lo, Lo, 0, True);
  C('-', 0, 0, 0); C('-', 1, 0, 1); C('-', 0, 1, -1);
  C('-', Hi, 0, Hi); C('-', Lo, 0, Lo);
  C('-', Hi, Hi, 0); C('-', Lo, Lo, 0); C('-', -1, Lo, Hi);
  C('-', Hi, -1, 0, True); C('-', Lo, 1, 0, True);
  C('-', 0, Lo, 0, True); C('-', Lo, Hi, 0, True);
  C('-', Hi, Lo, 0, True);
  C('*', 0, 0, 0); C('*', 0, 1, 0); C('*', 1, 0, 0);
  C('*', 1, 1, 1); C('*', 0, Lo, 0); C('*', Lo, 0, 0);
  C('*', Hi, 0, 0); C('*', 1, Lo, Lo); C('*', Lo, 1, Lo);
  C('*', 1, Hi, Hi); C('*', Hi, 1, Hi); C('*', Hi, -1, -Hi);
  C('*', -1, -1, 1); C('*', -2, 2, -4); C('*', -2, -2, 4);
  C('*', Hi, 2, 0, True); C('*', Lo, 2, 0, True);
  C('*', Lo, -1, 0, True); C('*', -1, Lo, 0, True);
  C('i', 0, 0, 0); C('i', Hi, 0, Hi); C('i', Lo, Hi, -1);
  C('i', Hi - 1, 1, Hi); C('i', Lo, -1, 0, True); C('i', -1, Lo, 0, True);
  C('i', Hi, 1, 0, True); C('i', Hi, Hi, 0, True);
  C('d', 0, 0, 0); C('d', Lo, 0, Lo); C('d', Lo + 1, 1, Lo); C('d', -1, Lo, Hi);
  C('d', Lo, 1, 0, True); C('d', Hi, -1, 0, True); C('d', 0, Lo, 0, True);
  C('p', Hi - 1, 0, Hi); C('p', Hi, 0, 0, True);
  C('m', Lo + 1, 0, Lo); C('m', Lo, 0, 0, True);
end;

procedure UnsignedChecks(Bits: Integer; Hi: QWord);

  procedure C(Op: Char; A, B, Expected: QWord; Overflow: Boolean = False);
  begin
    Check(False, Bits, Op, A, B, Expected, Overflow);
  end;

begin
  C('+', 0, 0, 0); C('+', 0, 1, 1); C('+', 1, 0, 1);
  C('+', Hi, 0, Hi); C('+', 0, Hi, Hi); C('+', Hi - 1, 1, Hi);
  C('+', Hi, 1, 0, True); C('+', 1, Hi, 0, True);
  C('+', Hi, Hi, 0, True);
  C('-', 0, 0, 0); C('-', 1, 0, 1); C('-', 1, 1, 0);
  C('-', Hi, 0, Hi); C('-', Hi, Hi, 0); C('-', Hi, Hi - 1, 1);
  C('-', 0, 1, 0, True); C('-', 0, Hi, 0, True);
  C('-', Hi - 1, Hi, 0, True);
  C('*', 0, 0, 0); C('*', 0, 1, 0); C('*', 1, 0, 0);
  C('*', 1, 1, 1); C('*', 0, Hi, 0); C('*', Hi, 0, 0);
  C('*', 1, Hi, Hi); C('*', Hi, 1, Hi); C('*', 2, 2, 4);
  C('*', Hi, 2, 0, True); C('*', 2, Hi, 0, True);
  C('*', Hi, Hi, 0, True);
  C('i', 0, 0, 0); C('i', Hi - 1, 1, Hi); C('i', 0, Hi, Hi);
  C('i', Hi, 1, 0, True); C('i', 1, Hi, 0, True); C('i', Hi, Hi, 0, True);
  C('d', 1, 1, 0); C('d', Hi, Hi, 0); C('d', Hi, Hi - 1, 1);
  C('d', 0, 1, 0, True); C('d', 0, Hi, 0, True); C('d', Hi - 1, Hi, 0, True);
  C('p', Hi - 1, 0, Hi); C('p', Hi, 0, 0, True);
  C('m', 1, 0, 0); C('m', 0, 0, 0, True);
end;

{$push}{$Q-}{$R-}
var
  Seed: QWord = 88172645463325252;

function NextRandom: QWord;
begin
  Seed := Seed xor (Seed shl 13);
  Seed := Seed xor (Seed shr 7);
  Seed := Seed xor (Seed shl 17);
  Result := Seed;
end;

{ a factor of random bit length and sign }
function RandomFactor: QWord;
begin
  Result := NextRandom shr (NextRandom mod 64);
  if Odd(NextRandom) then
    Result := -Result;
end;

function WrappedProduct(A, B: QWord): QWord;
begin
  Result := A * B;
end;

function Magnitude(A: Int64): QWord;
begin
  if A < 0 then
    Result := QWord(-A)
  else
    Result := QWord(A);
end;
{$pop}

{ 64 bit multiplications of random factors, the overflow is determined by
  a division }
procedure RandomMulChecks;
var
  I: Integer;
  A, B, MA, MB, Limit: QWord;
begin
  for I := 1 to 2000 do
    begin
      A := RandomFactor;
      B := RandomFactor;
      Check(False, 64, '*', A, B, WrappedProduct(A, B),
        (A <> 0) and (B > High(QWord) div A));
      MA := Magnitude(Int64(A));
      MB := Magnitude(Int64(B));
      if (Int64(A) < 0) <> (Int64(B) < 0) then
        Limit := QWord(1) shl 63
      else
        Limit := QWord(High(Int64));
      Check(True, 64, '*', A, B, WrappedProduct(A, B),
        (MA <> 0) and (MB > Limit div MA));
    end;
end;

{ the compiler can multiply two Cardinals without a sign }
function CardinalProduct(A, B: LongWord): Int64;
begin
  CardinalProduct := Int64(A) * B;
end;

procedure CardinalChecks;
begin
  Inc(Checks, 2);
  if CardinalProduct(2147483648, 4294967295) <> 9223372034707292160 then
    begin
      WriteLn('wrong product of two Cardinals');
      Inc(Failures);
    end;
  try
    CardinalProduct(4294967295, 4294967295);
    WriteLn('no overflow for two Cardinals');
    Inc(Failures);
  except
    on EIntOverflow do;
  end;
end;

begin
  SignedChecks(32, Low(LongInt), High(LongInt));
  UnsignedChecks(32, High(LongWord));
  SignedChecks(64, Low(Int64), High(Int64));
  UnsignedChecks(64, High(QWord));
  Check(True, 32, '*', 46340, 46340, 2147395600);
  Check(True, 32, '*', 46341, 46341, 0, True);
  Check(False, 32, '*', 65535, 65535, 4294836225);
  Check(False, 32, '*', 65536, 65536, 0, True);
  Check(True, 64, '*', 3037000499, 3037000499, 9223372030926249001);
  Check(True, 64, '*', 3037000500, 3037000500, 0, True);
  Check(False, 64, '*', 4294967295, 4294967295, 18446744065119617025);
  Check(False, 64, '*', 4294967296, 4294967296, 0, True);
  { the high dwords multiply to a multiple of 2^32 }
  Check(False, 64, '*', 281474976710656, 281474976710656, 0, True);
  Check(False, 64, '*', 281474976710657, 281474976710657, 0, True);
  { products which wrap around to a value not below the factors }
  Check(True, 64, '*', 4294967297, 4294967297, 0, True);
  Check(True, 64, '*', 5, 4611686018427387904, 0, True);
  Check(True, 64, '*', 4611686018427387904, 5, 0, True);
  Check(True, 64, '*', QWord(-5), 4611686018427387904, 0, True);
  Check(True, 64, '*', QWord(-4611686018427387904), 2, QWord(Low(Int64)));
  Check(True, 64, '*', 281474976710656, 281474976710656, 0, True);
  Check(False, 64, '*', 4294967297, 4294967297, 0, True);
  RandomMulChecks;
  CardinalChecks;
  if Failures <> 0 then Halt(1);
end.
