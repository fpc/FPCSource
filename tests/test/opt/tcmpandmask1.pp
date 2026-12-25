{ %OPT=-O2 }

{ Masks over the result of a comparison, and masks before a conversion to
  LongInt or a store of the low byte. The peephole optimizer combines them with
  the instruction before or after them. }

program tcmpandmask1;

{$mode objfpc}

var
  Failed: Boolean;

procedure Check(const Name: ShortString; Value, Expected: Int64);
begin
  if Value <> Expected then
    begin
      writeln('wrong: ', Name, ' ', Value, ', expected ', Expected);
      Failed := True;
    end;
end;

{ the result of a comparison is 0 or 1: only an odd mask keeps it }
function Mask2(A: Int64): LongInt; noinline;
begin
  Result := Ord(A < 0) and 2;
end;

function Mask3(A: Int64): LongInt; noinline;
begin
  Result := Ord(A < 0) and 3;
end;

function Mask6(A: QWord): LongInt; noinline;
begin
  Result := Ord(A = 0) and 6;
end;

function Mask7(A: QWord): LongInt; noinline;
begin
  Result := Ord(A = 0) and 7;
end;

{ the result of the comparison is used again after the mask }
function Again(A: Int64; C: LongInt): LongInt; noinline;
var
  B, D: LongInt;
begin
  B := Ord(A < 0);
  D := B and 1;
  Result := B * 10 + D * C;
end;

function AgainZero(A: QWord; P: PLongInt): LongInt; noinline;
var
  B: LongInt;
begin
  B := Ord(A = 0);
  P^ := B and 1;
  Result := B + 10;
end;

{ a negative mask keeps the upper half of the value }
function Low32(Q: QWord): Int64; noinline;
var
  L: LongInt;
begin
  L := LongInt(Q and QWord(-1024));
  Result := L;
end;

function Low32Positive(Q: QWord): Int64; noinline;
var
  L: LongInt;
begin
  L := LongInt(Q and 1023);
  Result := L;
end;

{ the masked value is the address and the value of the store }
procedure StoreLowByte(P: PtrUInt); noinline;
var
  Q: PtrUInt;
begin
  Q := P and PtrUInt(-257);
  PByte(Q)^ := Byte(Q);
end;

var
  Page: array[0..2047] of Byte;
  Address: PtrUInt;
  L, R: LongInt;
begin
  Check('A < 0, and 2', Mask2(-5), 0);
  Check('A < 0, and 3', Mask3(-5), 1);
  Check('A < 0, and 3, not', Mask3(5), 0);
  Check('A = 0, and 6', Mask6(0), 0);
  Check('A = 0, and 7', Mask7(0), 1);
  Check('A = 0, and 7, not', Mask7(5), 0);
  Check('A < 0, used again', Again(-5, 3), 13);
  Check('A < 0, used again, not', Again(5, 3), 0);
  L := -1;
  R := AgainZero(0, @L);
  Check('A = 0, used again', R * 10 + L, 111);
  R := AgainZero(5, @L);
  Check('A = 0, used again, not', R * 10 + L, 100);
  Check('low half', Low32(QWord($FFFFFFFF00000C01)), $C00);
  Check('low half, negative', Low32($0000000180000C01), -2147480576);
  Check('low half, positive mask', Low32Positive(QWord($FFFFFFFF00000C01)), 1);

  FillChar(Page, SizeOf(Page), $EE);
  { bit 8 of the address is set }
  Address := ((PtrUInt(@Page) + 1023) and not PtrUInt(511)) + 256 + 5;
  StoreLowByte(Address);
  Check('low byte of the address', PByte(Address - 256)^, 5);
  Check('the byte at the other address', PByte(Address)^, $EE);

  if Failed then
    halt(1);
  writeln('ok');
end.
