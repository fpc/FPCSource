{ the type and the value an integer expression gives an inline variable: those of Delphi 13.2, whose
  results these rows are (its anonymous type 0..2147483647 is a LongInt here). An operation has the
  type its operands need, on 32-bit and 64-bit targets alike, and is computed in it }
program tinlvar27;

{$mode delphi}
{$modeswitch inlinevars}
{$q-}{$r-}

uses
  SysUtils, Math;

type
  TSub = 2..5;
  TBig = 0..100000;
  TMyInt = type LongInt;
  TE = (eA, eB, eC);
  TBits<T> = record Value: T; end;
  TObj<T> = class end;

const
  C5 = 5;
  CN1 = -1;
  CBig = 3000000000;
  C5E = 2 + 3;
  C5T: LongInt = 5;
  C5TB: Byte = 5;
  C5C = Cardinal(5);
  C5I = Integer(5);
  C5B = Byte(5);
  CI64 = Int64(5);

var
  B: Byte = 200;
  SI: ShortInt = -5;
  W: Word = 60000;
  SM: SmallInt = -300;
  I: LongInt = -7;
  M: LongInt = High(LongInt);
  C: LongWord = 4000000000;
  C0: LongWord = 0;
  J: Int64 = 9;
  JN: Int64 = -9;
  U: QWord = 10;
  E: TE = eB;
  Sb: TSub = 3;
  Bg: TBig = 100;
  Failed: LongInt = 0;

function K(const v: ShortInt): string; overload; begin Result := 'ShortInt'; end;
function K(const v: Byte): string; overload; begin Result := 'Byte'; end;
function K(const v: SmallInt): string; overload; begin Result := 'SmallInt'; end;
function K(const v: Word): string; overload; begin Result := 'Word'; end;
function K(const v: LongInt): string; overload; begin Result := 'LongInt'; end;
function K(const v: LongWord): string; overload; begin Result := 'LongWord'; end;
function K(const v: Int64): string; overload; begin Result := 'Int64'; end;
function K(const v: QWord): string; overload; begin Result := 'QWord'; end;

function S(const v: Int64): string; overload; begin Str(v, Result); end;
function S(const v: QWord): string; overload; begin Str(v, Result); end;

procedure Row(const aExpr, aType, aValue, aWantType, aWantValue: string);
begin
  if (aType <> aWantType) or (aValue <> aWantValue) then
    begin
      Writeln(aExpr, ': got ', aType, ' ', aValue, ', expected ', aWantType, ' ', aWantValue);
      Inc(Failed);
    end;
end;

procedure Rows1;
begin
  begin var x := -B; Row('-B', K(x), S(x), 'LongInt', '-200') end;
  begin var x := -SI; Row('-SI', K(x), S(x), 'LongInt', '5') end;
  begin var x := -W; Row('-W', K(x), S(x), 'LongInt', '-60000') end;
  begin var x := -C; Row('-C', K(x), S(x), 'Int64', '-4000000000') end;
  begin var x := -J; Row('-J', K(x), S(x), 'Int64', '-9') end;
  begin var x := -I; Row('-I', K(x), S(x), 'LongInt', '7') end;
  begin var x := -Bg; Row('-Bg', K(x), S(x), 'LongInt', '-100') end;
  begin var x := +B; Row('+B', K(x), S(x), 'LongInt', '200') end;
  begin var x := +C; Row('+C', K(x), S(x), 'LongWord', '4000000000') end;
  begin var x := +SI; Row('+SI', K(x), S(x), 'LongInt', '-5') end;
  begin var x := +W; Row('+W', K(x), S(x), 'LongInt', '60000') end;
  begin var x := +U; Row('+U', K(x), S(x), 'QWord', '10') end;
  begin var x := not Byte(7); Row('not Byte(7)', K(x), S(x), 'LongInt', '-8') end;
  begin var x := not Word(7); Row('not Word(7)', K(x), S(x), 'LongInt', '-8') end;
  begin var x := not ShortInt(7); Row('not ShortInt(7)', K(x), S(x), 'LongInt', '-8') end;
  begin var x := not 7; Row('not 7', K(x), S(x), 'LongInt', '-8') end;
  begin var x := not Cardinal(7); Row('not Cardinal(7)', K(x), S(x), 'LongWord', '4294967288') end;
  begin var x := not Integer(7); Row('not Integer(7)', K(x), S(x), 'LongInt', '-8') end;
  begin var x := not Int64(7); Row('not Int64(7)', K(x), S(x), 'Int64', '-8') end;
  begin var x := not UInt64(7); Row('not UInt64(7)', K(x), S(x), 'QWord', '18446744073709551608') end;
  begin var x := not 3000000000; Row('not 3000000000', K(x), S(x), 'LongInt', '1294967295') end;
  begin var x := not B; Row('not B', K(x), S(x), 'Byte', '55') end;
  begin var x := not SI; Row('not SI', K(x), S(x), 'ShortInt', '4') end;
  begin var x := not W; Row('not W', K(x), S(x), 'Word', '5535') end;
  begin var x := not C; Row('not C', K(x), S(x), 'LongWord', '294967295') end;
  begin var x := not I; Row('not I', K(x), S(x), 'LongInt', '6') end;
  begin var x := not U; Row('not U', K(x), S(x), 'QWord', '18446744073709551605') end;
  begin var x := -Cardinal(5); Row('-Cardinal(5)', K(x), S(x), 'LongInt', '-5') end;
  begin var x := -Byte(5); Row('-Byte(5)', K(x), S(x), 'LongInt', '-5') end;
  begin var x := -Int64(5); Row('-Int64(5)', K(x), S(x), 'LongInt', '-5') end;
  begin var x := -3000000000; Row('-3000000000', K(x), S(x), 'Int64', '-3000000000') end;
  begin var x := -2147483648; Row('-2147483648', K(x), S(x), 'LongInt', '-2147483648') end;
  begin var x := -9223372036854775808; Row('-9223372036854775808', K(x), S(x), 'Int64', '-9223372036854775808') end;
  begin var x := B and W; Row('B and W', K(x), S(x), 'Word', '64') end;
  begin var x := B or W; Row('B or W', K(x), S(x), 'Word', '60136') end;
  begin var x := B xor SI; Row('B xor SI', K(x), S(x), 'SmallInt', '-205') end;
  begin var x := B and SI; Row('B and SI', K(x), S(x), 'SmallInt', '200') end;
  begin var x := SI and SM; Row('SI and SM', K(x), S(x), 'SmallInt', '-304') end;
  begin var x := B and SM; Row('B and SM', K(x), S(x), 'SmallInt', '192') end;
  begin var x := W and SM; Row('W and SM', K(x), S(x), 'LongInt', '59968') end;
  begin var x := W or B; Row('W or B', K(x), S(x), 'Word', '60136') end;
  begin var x := W or SI; Row('W or SI', K(x), S(x), 'LongInt', '-5') end;
  begin var x := B and 300; Row('B and 300', K(x), S(x), 'SmallInt', '8') end;
  begin var x := B or 300; Row('B or 300', K(x), S(x), 'SmallInt', '492') end;
  begin var x := B xor 300; Row('B xor 300', K(x), S(x), 'SmallInt', '484') end;
  begin var x := B and -1; Row('B and -1', K(x), S(x), 'SmallInt', '200') end;
  begin var x := B or -1; Row('B or -1', K(x), S(x), 'SmallInt', '-1') end;
  begin var x := B xor 255; Row('B xor 255', K(x), S(x), 'Byte', '55') end;
  begin var x := B and 256; Row('B and 256', K(x), S(x), 'SmallInt', '0') end;
  begin var x := B and Integer(3); Row('B and Integer(3)', K(x), S(x), 'LongInt', '0') end;
end;

procedure Rows2;
begin
  begin var x := B and Byte(3); Row('B and Byte(3)', K(x), S(x), 'Byte', '0') end;
  begin var x := B or Word(300); Row('B or Word(300)', K(x), S(x), 'Word', '492') end;
  begin var x := SI and 255; Row('SI and 255', K(x), S(x), 'SmallInt', '251') end;
  begin var x := SI or 1; Row('SI or 1', K(x), S(x), 'ShortInt', '-5') end;
  begin var x := SI or 200; Row('SI or 200', K(x), S(x), 'SmallInt', '-5') end;
  begin var x := SI and -2; Row('SI and -2', K(x), S(x), 'ShortInt', '-6') end;
  begin var x := W and $FFFF; Row('W and $FFFF', K(x), S(x), 'Word', '60000') end;
  begin var x := W and $FFFFF; Row('W and $FFFFF', K(x), S(x), 'LongInt', '60000') end;
  begin var x := W or 70000; Row('W or 70000', K(x), S(x), 'LongInt', '129904') end;
  begin var x := Sb and 1; Row('Sb and 1', K(x), S(x), 'ShortInt', '1') end;
  begin var x := Sb or 8; Row('Sb or 8', K(x), S(x), 'ShortInt', '11') end;
  begin var x := B and I; Row('B and I', K(x), S(x), 'LongInt', '200') end;
  begin var x := I and B; Row('I and B', K(x), S(x), 'LongInt', '200') end;
  begin var x := B or I; Row('B or I', K(x), S(x), 'LongInt', '-7') end;
  begin var x := C and B; Row('C and B', K(x), S(x), 'LongWord', '0') end;
  begin var x := C or B; Row('C or B', K(x), S(x), 'LongWord', '4000000200') end;
  begin var x := C and SI; Row('C and SI', K(x), S(x), 'LongWord', '4000000000') end;
  begin var x := C or SI; Row('C or SI', K(x), S(x), 'Int64', '-5') end;
  begin var x := C and I; Row('C and I', K(x), S(x), 'LongWord', '4000000000') end;
  begin var x := I and C; Row('I and C', K(x), S(x), 'LongWord', '4000000000') end;
  begin var x := C xor I; Row('C xor I', K(x), S(x), 'Int64', '-4000000007') end;
  begin var x := C and $FF; Row('C and $FF', K(x), S(x), 'LongWord', '0') end;
  begin var x := C or $FF; Row('C or $FF', K(x), S(x), 'LongWord', '4000000255') end;
  begin var x := I and $FF; Row('I and $FF', K(x), S(x), 'LongInt', '249') end;
  begin var x := I and $FFFFFFFF; Row('I and $FFFFFFFF', K(x), S(x), 'LongWord', '4294967289') end;
  begin var x := I or $80000000; Row('I or $80000000', K(x), S(x), 'Int64', '-7') end;
  begin var x := C and -1; Row('C and -1', K(x), S(x), 'LongWord', '4000000000') end;
  begin var x := C or -1; Row('C or -1', K(x), S(x), 'Int64', '-1') end;
  begin var x := C and Integer(-1); Row('C and Integer(-1)', K(x), S(x), 'LongWord', '4000000000') end;
  begin var x := J and I; Row('J and I', K(x), S(x), 'Int64', '9') end;
  begin var x := J and C; Row('J and C', K(x), S(x), 'Int64', '0') end;
  begin var x := J and $FF; Row('J and $FF', K(x), S(x), 'Int64', '9') end;
  begin var x := J or 1; Row('J or 1', K(x), S(x), 'Int64', '9') end;
  begin var x := B and J; Row('B and J', K(x), S(x), 'Int64', '8') end;
  begin var x := U and 1; Row('U and 1', K(x), S(x), 'QWord', '0') end;
  begin var x := U and I; Row('U and I', K(x), S(x), 'QWord', '8') end;
  begin var x := U or J; Row('U or J', K(x), S(x), 'QWord', '11') end;
  begin var x := U and -1; Row('U and -1', K(x), S(x), 'QWord', '10') end;
  begin var x := J and U; Row('J and U', K(x), S(x), 'QWord', '8') end;
  begin var x := B + W; Row('B + W', K(x), S(x), 'LongInt', '60200') end;
  begin var x := B - W; Row('B - W', K(x), S(x), 'LongInt', '-59800') end;
  begin var x := B * B; Row('B * B', K(x), S(x), 'LongInt', '40000') end;
  begin var x := SI + B; Row('SI + B', K(x), S(x), 'LongInt', '195') end;
  begin var x := SI + SI; Row('SI + SI', K(x), S(x), 'LongInt', '-10') end;
  begin var x := C + B; Row('C + B', K(x), S(x), 'LongWord', '4000000200') end;
  begin var x := C + SI; Row('C + SI', K(x), S(x), 'Int64', '3999999995') end;
  begin var x := C + W; Row('C + W', K(x), S(x), 'LongWord', '4000060000') end;
  begin var x := C - B; Row('C - B', K(x), S(x), 'LongWord', '3999999800') end;
  begin var x := C - C; Row('C - C', K(x), S(x), 'LongWord', '0') end;
  begin var x := C - 1; Row('C - 1', K(x), S(x), 'LongWord', '3999999999') end;
end;

procedure Rows3;
begin
  begin var x := C + I; Row('C + I', K(x), S(x), 'Int64', '3999999993') end;
  begin var x := C - I; Row('C - I', K(x), S(x), 'Int64', '4000000007') end;
  begin var x := I * I; Row('I * I', K(x), S(x), 'LongInt', '49') end;
  begin var x := I * J; Row('I * J', K(x), S(x), 'Int64', '-63') end;
  begin var x := U - 1; Row('U - 1', K(x), S(x), 'QWord', '9') end;
  begin var x := U + J; Row('U + J', K(x), S(x), 'QWord', '19') end;
  begin var x := U * C; Row('U * C', K(x), S(x), 'QWord', '40000000000') end;
  begin var x := U + C; Row('U + C', K(x), S(x), 'QWord', '4000000010') end;
  begin var x := J + C; Row('J + C', K(x), S(x), 'Int64', '4000000009') end;
  begin var x := Sb + 1; Row('Sb + 1', K(x), S(x), 'LongInt', '4') end;
  begin var x := Bg + 1; Row('Bg + 1', K(x), S(x), 'LongInt', '101') end;
  begin var x := Bg + C; Row('Bg + C', K(x), S(x), 'LongWord', '4000000100') end;
  begin var x := Bg + Bg; Row('Bg + Bg', K(x), S(x), 'LongInt', '200') end;
  begin var x := Bg - 1; Row('Bg - 1', K(x), S(x), 'LongInt', '99') end;
  begin var x := C + Byte(5); Row('C + Byte(5)', K(x), S(x), 'LongWord', '4000000005') end;
  begin var x := C + ShortInt(5); Row('C + ShortInt(5)', K(x), S(x), 'Int64', '4000000005') end;
  begin var x := C + Word(5); Row('C + Word(5)', K(x), S(x), 'LongWord', '4000000005') end;
  begin var x := C + Ord('a'); Row('C + Ord(''a'')', K(x), S(x), 'LongWord', '4000000097') end;
  begin var x := C + Cardinal(5); Row('C + Cardinal(5)', K(x), S(x), 'LongWord', '4000000005') end;
  begin var x := C + Integer(5); Row('C + Integer(5)', K(x), S(x), 'Int64', '4000000005') end;
  begin var x := C + Int64(5); Row('C + Int64(5)', K(x), S(x), 'Int64', '4000000005') end;
  begin var x := C + TMyInt(5); Row('C + TMyInt(5)', K(x), S(x), 'Int64', '4000000005') end;
  begin var x := C + TBig(5); Row('C + TBig(5)', K(x), S(x), 'LongWord', '4000000005') end;
  begin var x := C + High(Byte); Row('C + High(Byte)', K(x), S(x), 'LongWord', '4000000255') end;
  begin var x := C + High(Integer); Row('C + High(Integer)', K(x), S(x), 'Int64', '6147483647') end;
  begin var x := C + MaxInt; Row('C + MaxInt', K(x), S(x), 'Int64', '6147483647') end;
  begin var x := C + Low(Cardinal); Row('C + Low(Cardinal)', K(x), S(x), 'LongWord', '4000000000') end;
  begin var x := C + Low(Word); Row('C + Low(Word)', K(x), S(x), 'LongWord', '4000000000') end;
  begin var x := B + Integer(1); Row('B + Integer(1)', K(x), S(x), 'LongInt', '201') end;
  begin var x := B + Byte(1); Row('B + Byte(1)', K(x), S(x), 'LongInt', '201') end;
  begin var x := I + Cardinal(5); Row('I + Cardinal(5)', K(x), S(x), 'Int64', '-2') end;
  begin var x := I + Byte(5); Row('I + Byte(5)', K(x), S(x), 'LongInt', '-2') end;
  begin var x := I + Low(Cardinal); Row('I + Low(Cardinal)', K(x), S(x), 'Int64', '-7') end;
  begin var x := C5; Row('C5', K(x), S(x), 'LongInt', '5') end;
  begin var x := CBig; Row('CBig', K(x), S(x), 'LongWord', '3000000000') end;
  begin var x := C5T; Row('C5T', K(x), S(x), 'LongInt', '5') end;
  begin var x := C5TB; Row('C5TB', K(x), S(x), 'Byte', '5') end;
  begin var x := C5B; Row('C5B', K(x), S(x), 'LongInt', '5') end;
  begin var x := C5C; Row('C5C', K(x), S(x), 'LongWord', '5') end;
  begin var x := C5I; Row('C5I', K(x), S(x), 'LongInt', '5') end;
  begin var x := CI64; Row('CI64', K(x), S(x), 'Int64', '5') end;
  begin var x := C + C5; Row('C + C5', K(x), S(x), 'LongWord', '4000000005') end;
  begin var x := C + CN1; Row('C + CN1', K(x), S(x), 'Int64', '3999999999') end;
  begin var x := I + CBig; Row('I + CBig', K(x), S(x), 'Int64', '2999999993') end;
  begin var x := C + C5E; Row('C + C5E', K(x), S(x), 'LongWord', '4000000005') end;
  begin var x := C + C5T; Row('C + C5T', K(x), S(x), 'Int64', '4000000005') end;
  begin var x := C + C5TB; Row('C + C5TB', K(x), S(x), 'LongWord', '4000000005') end;
  begin var x := C + C5C; Row('C + C5C', K(x), S(x), 'LongWord', '4000000005') end;
  begin var x := C + C5I; Row('C + C5I', K(x), S(x), 'Int64', '4000000005') end;
  begin var x := C + C5B; Row('C + C5B', K(x), S(x), 'LongWord', '4000000005') end;
end;

procedure Rows4;
begin
  begin var x := I + C5C; Row('I + C5C', K(x), S(x), 'Int64', '-2') end;
  begin var x := I + CI64; Row('I + CI64', K(x), S(x), 'Int64', '-2') end;
  begin var x := C + (C5 + 1); Row('C + (C5 + 1)', K(x), S(x), 'LongWord', '4000000006') end;
  begin var x := C + (C5I + 1); Row('C + (C5I + 1)', K(x), S(x), 'LongWord', '4000000006') end;
  begin var x := C + (C5B + 1); Row('C + (C5B + 1)', K(x), S(x), 'LongWord', '4000000006') end;
  begin var x := C + (C5C + 1); Row('C + (C5C + 1)', K(x), S(x), 'LongWord', '4000000006') end;
  begin var x := C + (CI64 + 1); Row('C + (CI64 + 1)', K(x), S(x), 'Int64', '4000000006') end;
  begin var x := I + (Cardinal(2) + 3); Row('I + (Cardinal(2) + 3)', K(x), S(x), 'LongInt', '-2') end;
  begin var x := I + (C5C + 1); Row('I + (C5C + 1)', K(x), S(x), 'LongInt', '-1') end;
  begin var x := I + (Cardinal(5) and 3); Row('I + (Cardinal(5) and 3)', K(x), S(x), 'LongInt', '-6') end;
  begin var x := I + (Cardinal($FFFFFFF0) + 1); Row('I + (Cardinal($FFFFFFF0) + 1)', K(x), S(x), 'Int64', '4294967274') end;
  begin var x := C + -5; Row('C + -5', K(x), S(x), 'Int64', '3999999995') end;
  begin var x := C + -Integer(5); Row('C + -Integer(5)', K(x), S(x), 'Int64', '3999999995') end;
  begin var x := C + (-(-5)); Row('C + (-(-5))', K(x), S(x), 'LongWord', '4000000005') end;
  begin var x := C + (-Integer(-5)); Row('C + (-Integer(-5))', K(x), S(x), 'LongWord', '4000000005') end;
  begin var x := C + (not 0); Row('C + (not 0)', K(x), S(x), 'Int64', '3999999999') end;
  begin var x := C + (not -6); Row('C + (not -6)', K(x), S(x), 'LongWord', '4000000005') end;
  begin var x := C + (not Integer(-6)); Row('C + (not Integer(-6))', K(x), S(x), 'LongWord', '4000000005') end;
  begin var x := C + (Integer(5) shl 1); Row('C + (Integer(5) shl 1)', K(x), S(x), 'LongWord', '4000000010') end;
  begin var x := C + (5 shl 1); Row('C + (5 shl 1)', K(x), S(x), 'LongWord', '4000000010') end;
  begin var x := C + (Byte(7) and 3); Row('C + (Byte(7) and 3)', K(x), S(x), 'LongWord', '4000000003') end;
  begin var x := C + (Integer(7) and 3); Row('C + (Integer(7) and 3)', K(x), S(x), 'LongWord', '4000000003') end;
  begin var x := C + (5 - 3); Row('C + (5 - 3)', K(x), S(x), 'LongWord', '4000000002') end;
  begin var x := C + (Integer(5) div 2); Row('C + (Integer(5) div 2)', K(x), S(x), 'LongWord', '4000000002') end;
  begin var x := C + (Integer(5) div 1); Row('C + (Integer(5) div 1)', K(x), S(x), 'LongWord', '4000000005') end;
  begin var x := C + (3 - 5); Row('C + (3 - 5)', K(x), S(x), 'Int64', '3999999998') end;
  begin var x := C + Integer(5) * 2; Row('C + Integer(5) * 2', K(x), S(x), 'LongWord', '4000000010') end;
  begin var x := C + (10 div 2); Row('C + (10 div 2)', K(x), S(x), 'LongWord', '4000000005') end;
  begin var x := C + (+5); Row('C + (+5)', K(x), S(x), 'LongWord', '4000000005') end;
  begin var x := C + (+Integer(5)); Row('C + (+Integer(5))', K(x), S(x), 'Int64', '4000000005') end;
  begin var x := C + (Integer(5)); Row('C + (Integer(5))', K(x), S(x), 'Int64', '4000000005') end;
  begin var x := C + Integer(2 + 3); Row('C + Integer(2 + 3)', K(x), S(x), 'Int64', '4000000005') end;
  begin var x := I + (3000000000 - 1); Row('I + (3000000000 - 1)', K(x), S(x), 'Int64', '2999999992') end;
  begin var x := C + (I mod 1); Row('C + (I mod 1)', K(x), S(x), 'Int64', '4000000000') end;
  begin var x := C + 1 + 2; Row('C + 1 + 2', K(x), S(x), 'LongWord', '4000000003') end;
  begin var x := C + 1 - 2; Row('C + 1 - 2', K(x), S(x), 'LongWord', '3999999999') end;
  begin var x := I + 1 + 2; Row('I + 1 + 2', K(x), S(x), 'LongInt', '-4') end;
  begin var x := B + 1 + 2; Row('B + 1 + 2', K(x), S(x), 'LongInt', '203') end;
  begin var x := B - 1 + C; Row('B - 1 + C', K(x), S(x), 'Int64', '4000000199') end;
  begin var x := I + 2147483648; Row('I + 2147483648', K(x), S(x), 'Int64', '2147483641') end;
  begin var x := I + 4294967296; Row('I + 4294967296', K(x), S(x), 'Int64', '4294967289') end;
  begin var x := I - 9223372036854775808; Row('I - 9223372036854775808', K(x), S(x), 'QWord', '9223372036854775801') end;
  begin var x := C + 4294967296; Row('C + 4294967296', K(x), S(x), 'Int64', '8294967296') end;
  begin var x := C + 9223372036854775808; Row('C + 9223372036854775808', K(x), S(x), 'QWord', '9223372040854775808') end;
  begin var x := J + 1; Row('J + 1', K(x), S(x), 'Int64', '10') end;
  begin var x := U + 1; Row('U + 1', K(x), S(x), 'QWord', '11') end;
  begin var x := B + 3000000000; Row('B + 3000000000', K(x), S(x), 'LongWord', '3000000200') end;
  begin var x := SI + 3000000000; Row('SI + 3000000000', K(x), S(x), 'Int64', '2999999995') end;
  begin var x := B + 9223372036854775808; Row('B + 9223372036854775808', K(x), S(x), 'QWord', '9223372036854776008') end;
  begin var x := 9223372036854775808; Row('9223372036854775808', K(x), S(x), 'QWord', '9223372036854775808') end;
end;

procedure Rows5;
begin
  begin var x := 9223372036854775807; Row('9223372036854775807', K(x), S(x), 'Int64', '9223372036854775807') end;
  begin var x := 4294967295; Row('4294967295', K(x), S(x), 'LongWord', '4294967295') end;
  begin var x := 4294967296; Row('4294967296', K(x), S(x), 'Int64', '4294967296') end;
  begin var x := 2147483648; Row('2147483648', K(x), S(x), 'LongWord', '2147483648') end;
  begin var x := 2147483647; Row('2147483647', K(x), S(x), 'LongInt', '2147483647') end;
  begin var x := B div B; Row('B div B', K(x), S(x), 'LongInt', '1') end;
  begin var x := B div 1; Row('B div 1', K(x), S(x), 'LongInt', '200') end;
  begin var x := B mod 7; Row('B mod 7', K(x), S(x), 'LongInt', '4') end;
  begin var x := C div 2; Row('C div 2', K(x), S(x), 'LongWord', '2000000000') end;
  begin var x := C div I; Row('C div I', K(x), S(x), 'Int64', '-571428571') end;
  begin var x := I div C; Row('I div C', K(x), S(x), 'Int64', '0') end;
  begin var x := C mod 10; Row('C mod 10', K(x), S(x), 'LongWord', '0') end;
  begin var x := C mod -10; Row('C mod -10', K(x), S(x), 'Int64', '0') end;
  begin var x := I mod 10; Row('I mod 10', K(x), S(x), 'LongInt', '-7') end;
  begin var x := I mod C; Row('I mod C', K(x), S(x), 'Int64', '-7') end;
  begin var x := J div B; Row('J div B', K(x), S(x), 'Int64', '0') end;
  begin var x := U div 3; Row('U div 3', K(x), S(x), 'QWord', '3') end;
  begin var x := U mod 10; Row('U mod 10', K(x), S(x), 'QWord', '0') end;
  begin var x := U div I; Row('U div I', K(x), S(x), 'QWord', '0') end;
  begin var x := U div J; Row('U div J', K(x), S(x), 'QWord', '1') end;
  begin var x := W div B; Row('W div B', K(x), S(x), 'LongInt', '300') end;
  begin var x := Bg div 2; Row('Bg div 2', K(x), S(x), 'LongInt', '50') end;
  begin var x := I div 1; Row('I div 1', K(x), S(x), 'LongInt', '-7') end;
  begin var x := I mod 1; Row('I mod 1', K(x), S(x), 'LongInt', '0') end;
  begin var x := C div 1; Row('C div 1', K(x), S(x), 'LongWord', '4000000000') end;
  begin var x := SI div SI; Row('SI div SI', K(x), S(x), 'LongInt', '1') end;
  begin var x := 7 div 2; Row('7 div 2', K(x), S(x), 'LongInt', '3') end;
  begin var x := Byte(7) div 2; Row('Byte(7) div 2', K(x), S(x), 'LongInt', '3') end;
  begin var x := Cardinal(7) div 2; Row('Cardinal(7) div 2', K(x), S(x), 'LongInt', '3') end;
  begin var x := Int64(7) div 2; Row('Int64(7) div 2', K(x), S(x), 'Int64', '3') end;
  begin var x := UInt64(7) mod 4; Row('UInt64(7) mod 4', K(x), S(x), 'QWord', '3') end;
  begin var x := -7 div 2; Row('-7 div 2', K(x), S(x), 'LongInt', '-3') end;
  begin var x := -7 mod 3; Row('-7 mod 3', K(x), S(x), 'LongInt', '-1') end;
  begin var x := C div Integer(2); Row('C div Integer(2)', K(x), S(x), 'Int64', '2000000000') end;
  begin var x := B shl 1; Row('B shl 1', K(x), S(x), 'LongInt', '400') end;
  begin var x := B shr 1; Row('B shr 1', K(x), S(x), 'LongInt', '100') end;
  begin var x := B shl 0; Row('B shl 0', K(x), S(x), 'LongInt', '200') end;
  begin var x := W shl 4; Row('W shl 4', K(x), S(x), 'LongInt', '960000') end;
  begin var x := SI shl 1; Row('SI shl 1', K(x), S(x), 'LongInt', '-10') end;
  begin var x := SI shr 1; Row('SI shr 1', K(x), S(x), 'LongInt', '2147483645') end;
  begin var x := I shl 1; Row('I shl 1', K(x), S(x), 'LongInt', '-14') end;
  begin var x := I shr 1; Row('I shr 1', K(x), S(x), 'LongInt', '2147483644') end;
  begin var x := C shl 1; Row('C shl 1', K(x), S(x), 'LongWord', '3705032704') end;
  begin var x := C shr 1; Row('C shr 1', K(x), S(x), 'LongWord', '2000000000') end;
  begin var x := J shl 1; Row('J shl 1', K(x), S(x), 'Int64', '18') end;
  begin var x := JN shr 1; Row('JN shr 1', K(x), S(x), 'Int64', '9223372036854775803') end;
  begin var x := U shr 1; Row('U shr 1', K(x), S(x), 'QWord', '5') end;
  begin var x := I shl B; Row('I shl B', K(x), S(x), 'LongInt', '-1792') end;
  begin var x := I shl J; Row('I shl J', K(x), S(x), 'LongInt', '-3584') end;
  begin var x := B shl J; Row('B shl J', K(x), S(x), 'LongInt', '102400') end;
end;

procedure Rows6;
begin
  begin var x := C shl I; Row('C shl I', K(x), S(x), 'LongWord', '0') end;
  begin var x := Bg shl 1; Row('Bg shl 1', K(x), S(x), 'LongInt', '200') end;
  begin var x := Byte(5) shl 1; Row('Byte(5) shl 1', K(x), S(x), 'LongInt', '10') end;
  begin var x := Cardinal(5) shl 1; Row('Cardinal(5) shl 1', K(x), S(x), 'LongInt', '10') end;
  begin var x := 5 shl 1; Row('5 shl 1', K(x), S(x), 'LongInt', '10') end;
  begin var x := -5 shr 1; Row('-5 shr 1', K(x), S(x), 'LongInt', '2147483645') end;
  begin var x := -1 shr 1; Row('-1 shr 1', K(x), S(x), 'LongInt', '2147483647') end;
  begin var x := Integer(-1) shr 1; Row('Integer(-1) shr 1', K(x), S(x), 'LongInt', '2147483647') end;
  begin var x := ShortInt(-1) shr 1; Row('ShortInt(-1) shr 1', K(x), S(x), 'LongInt', '2147483647') end;
  begin var x := Byte(200) shl 4; Row('Byte(200) shl 4', K(x), S(x), 'LongInt', '3200') end;
  begin var x := 1 shl 31; Row('1 shl 31', K(x), S(x), 'LongInt', '-2147483648') end;
  begin var x := 1 shl 32; Row('1 shl 32', K(x), S(x), 'LongInt', '1') end;
  begin var x := 1 shl 40; Row('1 shl 40', K(x), S(x), 'LongInt', '256') end;
  begin var x := 3000000000 shl 1; Row('3000000000 shl 1', K(x), S(x), 'LongInt', '1705032704') end;
  begin var x := 3000000000 shr 1; Row('3000000000 shr 1', K(x), S(x), 'LongInt', '1500000000') end;
  begin var x := Cardinal(1) shl 31; Row('Cardinal(1) shl 31', K(x), S(x), 'LongWord', '2147483648') end;
  begin var x := Cardinal(1) shl 32; Row('Cardinal(1) shl 32', K(x), S(x), 'LongInt', '1') end;
  begin var x := Int64(1) shl 63; Row('Int64(1) shl 63', K(x), S(x), 'Int64', '-9223372036854775808') end;
  begin var x := Int64(1) shl 64; Row('Int64(1) shl 64', K(x), S(x), 'Int64', '1') end;
  begin var x := UInt64(1) shl 63; Row('UInt64(1) shl 63', K(x), S(x), 'QWord', '9223372036854775808') end;
  begin var x := Int64(-1) shr 1; Row('Int64(-1) shr 1', K(x), S(x), 'Int64', '9223372036854775807') end;
  begin var x := 4294967296 shl 1; Row('4294967296 shl 1', K(x), S(x), 'Int64', '8589934592') end;
  begin var x := 4294967296 shr 33; Row('4294967296 shr 33', K(x), S(x), 'Int64', '0') end;
  begin var x := 1 shl -1; Row('1 shl -1', K(x), S(x), 'LongInt', '-2147483648') end;
  begin var x := 3000000000 - 1; Row('3000000000 - 1', K(x), S(x), 'LongWord', '2999999999') end;
  begin var x := 4000000000 + 1; Row('4000000000 + 1', K(x), S(x), 'LongWord', '4000000001') end;
  begin var x := Cardinal(5) + 1; Row('Cardinal(5) + 1', K(x), S(x), 'LongInt', '6') end;
  begin var x := UInt64(5) + 6; Row('UInt64(5) + 6', K(x), S(x), 'QWord', '11') end;
  begin var x := Int64(5) + 1; Row('Int64(5) + 1', K(x), S(x), 'Int64', '6') end;
  begin var x := Int64(5) div 1; Row('Int64(5) div 1', K(x), S(x), 'Int64', '5') end;
  begin var x := Cardinal(5) + Integer(-6); Row('Cardinal(5) + Integer(-6)', K(x), S(x), 'Int64', '-1') end;
  begin var x := 5 - 6; Row('5 - 6', K(x), S(x), 'LongInt', '-1') end;
  begin var x := Byte(200) + Byte(100); Row('Byte(200) + Byte(100)', K(x), S(x), 'LongInt', '300') end;
  begin var x := Cardinal(5) * -1; Row('Cardinal(5) * -1', K(x), S(x), 'Int64', '-5') end;
  begin var x := Int64(5) and 3; Row('Int64(5) and 3', K(x), S(x), 'Int64', '1') end;
  begin var x := 3000000000 and 3; Row('3000000000 and 3', K(x), S(x), 'LongInt', '0') end;
  begin var x := 3000000000 or 1; Row('3000000000 or 1', K(x), S(x), 'LongWord', '3000000001') end;
  begin var x := -1 and 3000000000; Row('-1 and 3000000000', K(x), S(x), 'LongWord', '3000000000') end;
  begin var x := Byte(7) xor -1; Row('Byte(7) xor -1', K(x), S(x), 'LongInt', '-8') end;
  begin var x := Int64(M) + M; Row('Int64(M) + M', K(x), S(x), 'Int64', '4294967294') end;
  begin var x := Int64(1 shl 40); Row('Int64(1 shl 40)', K(x), S(x), 'Int64', '256') end;
end;

{ the same type for the counter of a loop, from its bounds. A counter of 64 bits needs a 64-bit CPU }
procedure Loops;
begin
  for var x := B to 300 do begin Row('B to 300', K(x), S(x), 'LongInt', '200'); Break end;
  for var x := C0 to 5 do begin Row('C0 to 5', K(x), S(x), 'LongWord', '0'); Break end;
  for var x := C0 to C5 do begin Row('C0 to C5', K(x), S(x), 'LongWord', '0'); Break end;
  for var x := Byte(1) to C do begin Row('Byte(1) to C', K(x), S(x), 'LongWord', '1'); Break end;
  for var x := 0 to C - 1 do begin Row('0 to C - 1', K(x), S(x), 'LongWord', '0'); Break end;
  for var x := 0 to B - 1 do begin Row('0 to B - 1', K(x), S(x), 'LongInt', '0'); Break end;
  for var x := SI to B do begin Row('SI to B', K(x), S(x), 'LongInt', '-5'); Break end;
  for var x := 0 to 3000000000 do begin Row('0 to 3000000000', K(x), S(x), 'LongWord', '0'); Break end;
{$ifdef cpu64}
  for var x := I to C do begin Row('I to C', K(x), S(x), 'Int64', '-7'); Break end;
  for var x := C0 to C5I do begin Row('C0 to C5I', K(x), S(x), 'Int64', '0'); Break end;
  for var x := C0 to MaxInt do begin Row('C0 to MaxInt', K(x), S(x), 'Int64', '0'); Break end;
  for var x := J to U do begin Row('J to U', K(x), S(x), 'QWord', '9'); Break end;
  for var x := 0 to 4294967296 do begin Row('0 to 4294967296', K(x), S(x), 'Int64', '0'); Break end;
{$endif cpu64}
end;

{ an operation without a constant is computed in its type, wherever the value goes }
procedure Wraps;
begin
  begin var x := M + 1; Row('M + 1', K(x), S(x), 'LongInt', '-2147483648') end;
  begin var x := Int64(M + M); Row('Int64(M + M)', K(x), S(x), 'Int64', '-2') end;
  begin var x := Int64(M) + M; Row('Int64(M) + M', K(x), S(x), 'Int64', '4294967294') end;
  begin var x := (M + M) > 0; Row('(M + M) > 0', '', S(Ord(x)), '', '0') end;
  begin var x := M + M > 0; Row('M + M > 0', '', S(Ord(x)), '', '0') end;
  begin var x := Int64((-M - 1) div -1); Row('Int64((-M - 1) div -1)', K(x), S(x), 'Int64', '-2147483648') end;
  begin var x := C div -1; Row('C div -1', K(x), S(x), 'Int64', '-4000000000') end;
  begin var x := I - I mod 4 + 1; Row('I - I mod 4 + 1', K(x), S(x), 'LongInt', '-3') end;
  begin var x := Int64(M * -1 - 2); Row('Int64(M * -1 - 2)', K(x), S(x), 'Int64', '2147483647') end;
  { not rows of Delphi's: a cast to a specialization that is written in place, and "**" (3 to a negative
    power is 0) }
  begin var x := TBits<Int64>(Int64(M + M)).Value; Row('TBits<Int64>(Int64(M + M)).Value', K(x), S(x), 'Int64', '-2') end;
  begin var x := Int64(PtrInt(Pointer(TObj<Byte>(Pointer(PtrInt(M + M)))))); Row('TObj<Byte>(Pointer(PtrInt(M + M)))', K(x), S(x), 'Int64', '-2') end;
  begin var x := 3 ** (M + M); Row('3 ** (M + M)', K(x), S(x), 'Int64', '0') end;
end;

{$q+}
{ and checked for overflow in it }
procedure Overflows;
var
  N: LongInt;

  procedure Expected(aRow: LongInt);
  begin
    Inc(N);
    if N <> aRow then
      Row('overflow row ' + S(aRow), '', 'none', '', 'EIntOverflow');
    N := aRow;
  end;

begin
  N := 0;
  try var x := M + 1; except on EIntOverflow do Expected(1) end;
  try var x := -2 - M; except on EIntOverflow do Expected(2) end;
  try var x := M * 2; except on EIntOverflow do Expected(3) end;
  try var x := W * W; except on EIntOverflow do Expected(4) end;
  try var x := C + C; except on EIntOverflow do Expected(5) end;
  try var x := C0 - 1; except on EIntOverflow do Expected(6) end;
  try var x := C * C; except on EIntOverflow do Expected(7) end;
  try var x := Int64(M + M); except on EIntOverflow do Expected(8) end;
  try var x := (M + M) > 0; except on EIntOverflow do Expected(9) end;
  try var x := J + (M + 1); except on EIntOverflow do Expected(10) end;
  if N <> 10 then
    Row('overflow rows', '', S(N), '', '10');
  { what fits is not reported }
  begin var x := M - 1; Row('M - 1', K(x), S(x), 'LongInt', '2147483646') end;
  begin var x := -M - 1; Row('-M - 1', K(x), S(x), 'LongInt', '-2147483648') end;
  begin var x := C + 294967295; Row('C + 294967295', K(x), S(x), 'LongWord', '4294967295') end;
  begin var x := C - C; Row('C - C', K(x), S(x), 'LongWord', '0') end;
  begin var x := (C0 + 65535) * 65537; Row('(C0 + 65535) * 65537', K(x), S(x), 'LongWord', '4294967295') end;
  begin var x := I div 2; Row('I div 2', K(x), S(x), 'LongInt', '-3') end;
end;
{$q-}

begin
  Rows1;
  Rows2;
  Rows3;
  Rows4;
  Rows5;
  Rows6;
  Loops;
  Wraps;
  Overflows;
  if Failed <> 0 then
    Halt(1);
  Writeln('ok');
end.