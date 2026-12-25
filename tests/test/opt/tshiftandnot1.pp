{ %OPT=-O2 }

{ A shifted value and the complement of another one. With `and` and `or`, the
  shift can be part of the instruction only if the shifted value is the one that
  the instruction inverts. }

program tshiftandnot1;

{$mode objfpc}

var
  Failed: Boolean;

procedure Check(const Name: ShortString; Value, Expected: QWord);
begin
  if Value <> Expected then
    begin
      writeln('wrong: ', Name, ' ', HexStr(Value, 16), ', expected ', HexStr(Expected, 16));
      Failed := True;
    end;
end;

function ShrAndNot(A, B: LongWord): LongWord; noinline;
begin
  Result := (A shr 4) and not B;
end;

function ShlAndNot(A, B: LongWord): LongWord; noinline;
begin
  Result := (A shl 4) and not B;
end;

function SarAndNot(A, B: LongInt): LongInt; noinline;
begin
  Result := SarLongint(A, 4) and not B;
end;

function ShrOrNot(A, B: LongWord): LongWord; noinline;
begin
  Result := (A shr 4) or not B;
end;

function ShlOrNot64(A, B: QWord): QWord; noinline;
begin
  Result := (A shl 8) or not B;
end;

function ShrAndNot64(A, B: QWord): QWord; noinline;
begin
  Result := (A shr 8) and not B;
end;

function ShrXorNot(A, B: LongWord): LongWord; noinline;
begin
  Result := (A shr 4) xor not B;
end;

{ the shifted value is the inverted one }
function AndNotShr(A, B: LongWord): LongWord; noinline;
begin
  Result := B and not (A shr 4);
end;

function OrNotShl(A, B: LongWord): LongWord; noinline;
begin
  Result := B or not (A shl 4);
end;

begin
  Check('shr, and not', ShrAndNot($12345678, $00000F0F), $01234060);
  Check('shl, and not', ShlAndNot($12345678, $0000F0F0), $23450700);
  Check('sar, and not', LongWord(SarAndNot(LongInt($82345678), $00000F0F)), $F8234060);
  Check('shr, or not', ShrOrNot($12345678, $FFFFFF00), $012345FF);
  Check('shl, or not, 64 bit', ShlOrNot64($0123456789ABCDEF, QWord($FFFFFFFFFFFF0000)), $23456789ABCDFFFF);
  Check('shr, and not, 64 bit', ShrAndNot64($0123456789ABCDEF, $FFFF), $0001234567890000);
  Check('shr, xor not', ShrXorNot($12345678, $FFFFFFFF), $01234567);
  Check('and not shr', AndNotShr($12345678, $FFFFFFFF), $FEDCBA98);
  Check('or not shl', OrNotShl($12345678, $0000000F), $DCBA987F);
  if Failed then
    halt(1);
  writeln('ok');
end.
