{ the types a real expression and an array constructor give an inline variable: a real value keeps its
  type, a real constant gets the best real type, in Delphi modes also a typecast one; the elements of
  an array have the type that holds them all, in whatever order they come }
program tinlvar28;

{$mode delphi}
{$modeswitch inlinevars}

var
  Failed: LongInt = 0;

function K(const v: ShortInt): string; overload; begin Result := 'ShortInt'; end;
function K(const v: Byte): string; overload; begin Result := 'Byte'; end;
function K(const v: SmallInt): string; overload; begin Result := 'SmallInt'; end;
function K(const v: Word): string; overload; begin Result := 'Word'; end;
function K(const v: LongInt): string; overload; begin Result := 'LongInt'; end;
function K(const v: LongWord): string; overload; begin Result := 'LongWord'; end;
function K(const v: Int64): string; overload; begin Result := 'Int64'; end;
function K(const v: QWord): string; overload; begin Result := 'QWord'; end;

procedure Check(const aRow: string; aOk: Boolean);
begin
  if not aOk then
    begin
      Writeln('failed: ', aRow);
      Inc(Failed);
    end;
end;

function SingleFunc: Single;
begin
  Result := 1.5;
end;

procedure Reals;
var
  S: Single;
  D: Double;
  C: Currency;
begin
  S := 1.5;
  D := 0.1;
  C := 1.25;
  var a1 := S;
  Check('a Single', SizeOf(a1) = SizeOf(Single));
  var a2 := D;
  Check('a Double', (SizeOf(a2) = SizeOf(Double)) and (a2 = D));
  var a3 := SingleFunc;
  Check('a Single function', SizeOf(a3) = SizeOf(Single));
  var a4 := Single(1.5);
  Check('a constant typecast to Single', SizeOf(a4) = SizeOf(Extended));
  var a5 := -Single(1.5);
  Check('its negation', (SizeOf(a5) = SizeOf(Extended)) and (a5 = -1.5));
  var a6 := 1.5;
  Check('a real constant', SizeOf(a6) = SizeOf(Extended));
  var a7 := 1.5 + 2.25;
  Check('an operation on real constants', (SizeOf(a7) = SizeOf(Extended)) and (a7 = 3.75));
  var a8 := 1 / 4;
  Check('a quotient of integer constants', (SizeOf(a8) = SizeOf(Extended)) and (a8 = 0.25));
  var a9 := C;
  Check('a Currency', (SizeOf(a9) = SizeOf(Currency)) and (a9 * 4 = 5));
  var b1 := [S, S];
  Check('[S, S]', SizeOf(b1[0]) = SizeOf(Single));
  var b2 := [S, D];
  Check('[S, D]', (SizeOf(b2[0]) = SizeOf(Double)) and (b2[1] = D));
  var b3 := [D, S];
  Check('[D, S]', (SizeOf(b3[0]) = SizeOf(Double)) and (b3[0] = D));
  var b4 := [1.5, 2.5];
  Check('[1.5, 2.5]', SizeOf(b4[0]) = SizeOf(Extended));
  var b5 := [1, 2.5];
  Check('[1, 2.5]', (SizeOf(b5[0]) = SizeOf(Extended)) and (b5[1] = 2.5));
  var b6 := [2.5, 1];
  Check('[2.5, 1]', (SizeOf(b6[0]) = SizeOf(Extended)) and (b6[1] = 1));
  var b7 := [C, C];
  Check('[C, C]', (SizeOf(b7[0]) = SizeOf(Currency)) and (b7[1] * 4 = 5));
  var b8 := [Single(1.5), 2.5];
  Check('[Single(1.5), 2.5]', b8[1] = 2.5);
end;

procedure Integers;
var
  B: Byte;
  W: Word;
  SI: ShortInt;
  I: LongInt;
  C: LongWord;
  J: Int64;
begin
  B := 200;
  W := 60000;
  SI := -5;
  I := -7;
  C := 4000000000;
  J := 5000000000;
  var a1 := [B];
  Check('[B]', (K(a1[0]) = 'Byte') and (a1[0] = 200));
  var a2 := [1, B];
  Check('[1, B]', (K(a2[0]) = 'LongInt') and (a2[0] = 1) and (a2[1] = 200));
  var a3 := [B, 1];
  Check('[B, 1]', (K(a3[0]) = 'LongInt') and (a3[0] = 200));
  var a4 := [B, W];
  Check('[B, W]', (K(a4[0]) = 'LongInt') and (a4[1] = 60000));
  var a5 := [SI, B];
  Check('[SI, B]', (K(a5[0]) = 'LongInt') and (a5[0] = -5) and (a5[1] = 200));
  var a6 := [I, C];
  Check('[I, C]', (K(a6[0]) = 'Int64') and (a6[0] = -7) and (a6[1] = 4000000000));
  var a7 := [C, 1];
  Check('[C, 1]', (K(a7[0]) = 'Int64') and (a7[0] = 4000000000));
  var a8 := [1, J];
  Check('[1, J]', (K(a8[0]) = 'Int64') and (a8[1] = 5000000000));
  var a9 := [1, 2];
  Check('[1, 2]', K(a9[0]) = 'LongInt');
  var b1 := [1, 3000000000];
  Check('[1, 3000000000]', (K(b1[0]) = 'Int64') and (b1[1] = 3000000000));
  var c1 := [Cardinal(5)];
  Check('[Cardinal(5)]', K(c1[0]) = 'LongWord');
  var c2 := [Byte(5)];
  Check('[Byte(5)]', K(c2[0]) = 'LongInt');
  var b2 := [-1, 3000000000];
  Check('[-1, 3000000000]', (K(b2[0]) = 'Int64') and (b2[0] = -1) and (b2[1] = 3000000000));
  { the order of the elements does not matter }
  var d1 := [B, W, C];
  Check('[B, W, C]', (K(d1[0]) = 'LongWord') and (d1[2] = 4000000000));
  var d2 := [C, B, W];
  Check('[C, B, W]', (K(d2[0]) = 'LongWord') and (d2[0] = 4000000000));
  var d3 := [B, SI, C];
  Check('[B, SI, C]', (K(d3[0]) = 'Int64') and (d3[1] = -5) and (d3[2] = 4000000000));
  var d4 := [C, B, SI];
  Check('[C, B, SI]', (K(d4[0]) = 'Int64') and (d4[0] = 4000000000) and (d4[2] = -5));
  var b3 := [B + B, 1];
  Check('[B + B, 1]', (K(b3[0]) = 'LongInt') and (b3[0] = 400));
end;

begin
  Reals;
  Integers;
  if Failed <> 0 then
    Halt(1);
  Writeln('ok');
end.