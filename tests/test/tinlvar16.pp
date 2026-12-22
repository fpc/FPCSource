program tinlvar16;

{ an inline variable inferred from a constant integer expression: an operation that is
  folded keeps the 64 bit type of an operand, and a shift its left operand's }

{$mode delphi}
{$modeswitch inlinevars}

const
  cI64 = Int64(5);
  cU64 = QWord(5);
  cPlain = 5;

var
  gFailed: LongInt = 0;

function K(const v: ShortInt): String; overload; begin Result := 'ShortInt'; end;
function K(const v: Byte): String; overload; begin Result := 'Byte'; end;
function K(const v: SmallInt): String; overload; begin Result := 'SmallInt'; end;
function K(const v: Word): String; overload; begin Result := 'Word'; end;
function K(const v: LongInt): String; overload; begin Result := 'LongInt'; end;
function K(const v: LongWord): String; overload; begin Result := 'LongWord'; end;
function K(const v: Int64): String; overload; begin Result := 'Int64'; end;
function K(const v: QWord): String; overload; begin Result := 'QWord'; end;

procedure Check(const aExpr, aGot, aWant: String);
begin
  if aGot <> aWant then
    begin
      Writeln(aExpr, ': got ', aGot, ', expected ', aWant);
      Inc(gFailed);
    end;
end;

procedure CheckValue(const aExpr: String; aGot, aWant: Int64);
begin
  if aGot <> aWant then
    begin
      Writeln(aExpr, ': got ', aGot, ', expected ', aWant);
      Inc(gFailed);
    end;
end;

begin
  var a01 := Int64(5) + 1;            Check('Int64(5) + 1', K(a01), 'Int64');
  var a02 := 1 + Int64(5);            Check('1 + Int64(5)', K(a02), 'Int64');
  var a03 := Int64(5) - 1;            Check('Int64(5) - 1', K(a03), 'Int64');
  var a04 := Int64(5) * 2;            Check('Int64(5) * 2', K(a04), 'Int64');
  var a05 := Int64(5) div 2;          Check('Int64(5) div 2', K(a05), 'Int64');
  var a06 := Int64(5) mod 2;          Check('Int64(5) mod 2', K(a06), 'Int64');
  var a07 := Int64(5) and 3;          Check('Int64(5) and 3', K(a07), 'Int64');
  var a08 := Int64(5) or 3;           Check('Int64(5) or 3', K(a08), 'Int64');
  var a09 := Int64(5) xor 3;          Check('Int64(5) xor 3', K(a09), 'Int64');
  var a10 := Int64(5) shl 1;          Check('Int64(5) shl 1', K(a10), 'Int64');
  var a11 := Int64(5) shr 1;          Check('Int64(5) shr 1', K(a11), 'Int64');
  var a12 := 1 shl Int64(5);          Check('1 shl Int64(5)', K(a12), 'LongInt');
  var a13 := -Int64(5);               Check('-Int64(5)', K(a13), 'LongInt');
  var a14 := Int64(5) + Int64(1);     Check('Int64(5) + Int64(1)', K(a14), 'Int64');
  var a15 := (Int64(5) + 1) + 1;      Check('(Int64(5) + 1) + 1', K(a15), 'Int64');
  var a16 := 1 + (2 * Int64(5));      Check('1 + (2 * Int64(5))', K(a16), 'Int64');
  var a17 := Int64(5) - Int64(5);     Check('Int64(5) - Int64(5)', K(a17), 'Int64');
  var a18 := Int64(5) + 1 - 6;        Check('Int64(5) + 1 - 6', K(a18), 'Int64');

  var b01 := QWord(5) + 1;            Check('QWord(5) + 1', K(b01), 'QWord');
  var b02 := QWord(5) * 2;            Check('QWord(5) * 2', K(b02), 'QWord');
  var b03 := QWord(5) shl 1;          Check('QWord(5) shl 1', K(b03), 'QWord');
  var b04 := QWord(5) + Int64(1);     Check('QWord(5) + Int64(1)', K(b04), 'QWord');
  var b05 := QWord(High(LongInt)) + 1; Check('QWord(High(LongInt)) + 1', K(b05), 'QWord');

  var c01 := cI64 + 1;                Check('cI64 + 1', K(c01), 'Int64');
  var c02 := cU64 + 1;                Check('cU64 + 1', K(c02), 'QWord');
  var c03 := cPlain + cI64;           Check('cPlain + cI64', K(c03), 'Int64');
  var c04 := cPlain + 1;              Check('cPlain + 1', K(c04), 'LongInt');

  var d01 := 5 + 1;                   Check('5 + 1', K(d01), 'LongInt');
  var d02 := 3000000000 + 1;          Check('3000000000 + 1', K(d02), 'LongWord');
  var d03 := 5000000000 - 4999999999; Check('5000000000 - 4999999999', K(d03), 'Int64');
  var d04 := High(Int64) - High(Int64); Check('High(Int64) - High(Int64)', K(d04), 'Int64');
  var d05 := Cardinal(5) + 1;         Check('Cardinal(5) + 1', K(d05), 'LongInt');
  var d06 := Byte(5) + 1;             Check('Byte(5) + 1', K(d06), 'LongInt');
  var d07 := SizeOf(Int64) + 1;       Check('SizeOf(Int64) + 1', K(d07), 'LongInt');
  var d08 := Ord('a') + Int64(1);     Check('Ord(''a'') + Int64(1)', K(d08), 'Int64');
  var d09 := Cardinal(5) + Int64(1);  Check('Cardinal(5) + Int64(1)', K(d09), 'Int64');

  const e01 = Int64(5) + 1;           Check('const = Int64(5) + 1', K(e01), 'Int64');
{$ifdef CPU64}
  { a loop counter of 64 bits needs a 64-bit CPU }
  for var f01 := Int64(1) + 0 to 1 do
    Check('for var := Int64(1) + 0 to 1', K(f01), 'Int64');
  for var f02 := 0 to Int64(0) + 1 do
    Check('for var := 0 to Int64(0) + 1', K(f02), 'Int64');
{$endif CPU64}

  { the values, and that the variables hold 64 bits }
  CheckValue('Int64(5) + 1', a01, 6);
  a01 := a01 shl 40;
  CheckValue('(Int64(5) + 1) shl 40 stored', a01, Int64(6) shl 40);
  CheckValue('QWord(5) * 2', b02, 10);
  CheckValue('5000000000 - 4999999999', d03, 1);
  CheckValue('1 shl Int64(5)', a12, 32);

  var g01 := 5 div Int64(1);          Check('5 div Int64(1)', K(g01), 'Int64');
  var g02 := Int64(5) div 1;          Check('Int64(5) div 1', K(g02), 'Int64');
  { a value that leaves 32 bits has the type of its literal }
  var g03 := Low(LongInt) div -1;     Check('Low(LongInt) div -1', K(g03), 'LongWord');
  CheckValue('Low(LongInt) div -1', g03, 2147483648);
  var g04 := High(LongInt) div -1;    Check('High(LongInt) div -1', K(g04), 'LongInt');
  CheckValue('High(LongInt) div -1', g04, -2147483647);
  var g05 := Int64(5) div -1;         Check('Int64(5) div -1', K(g05), 'Int64');
  CheckValue('Int64(5) div -1', g05, -5);

  { only the declared variable's type follows the operand: the constant expression itself
    is typed as everywhere else, outside and inside an initializer }
  if SizeOf(Int64(5) + 1) <> SizeOf(5 + 1) then
    begin
      Writeln('an ordinary constant expression changed its type');
      Inc(gFailed);
    end;
  var h01 := SizeOf(Int64(5) + 1);
  CheckValue('SizeOf(Int64(5) + 1) in an initializer', h01, SizeOf(5 + 1));
  var h02 := K(Int64(5) + 1);
  Check('an overload called with Int64(5) + 1 in an initializer', h02, K(5 + 1));
  var h03 := 0;
  for var h04: Byte := SizeOf(Int64(5) + 1) to SizeOf(5 + 1) do
    Inc(h03);
  CheckValue('a for var of a declared type: its bounds', h03, 1);

  if gFailed <> 0 then
    Halt(1);
  Writeln('ok');
end.
