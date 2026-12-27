{ %CPU=i386,x86_64,m68k }
{ %OPT=-O3 }

{ A variable that is shifted in a larger type and stored again: the shift can work
  on the variable itself only if this gives the same lower bits. }

program tshiftassign1;

{$mode objfpc}

type
  TRec = record
    S8: ShortInt;
    U8: Byte;
    S16: SmallInt;
    U16: Word;
    S32: LongInt;
    U32: LongWord;
    S64: Int64;
  end;
  PRec = ^TRec;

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

{ shr after a sign extension }

procedure ShrS8(P: PRec); noinline;
begin
  P^.S8 := P^.S8 shr 1;
end;

procedure ShrS8Count(P: PRec; Count: Byte); noinline;
begin
  P^.S8 := P^.S8 shr Count;
end;

procedure ShrS16(P: PRec); noinline;
begin
  P^.S16 := P^.S16 shr 3;
end;

procedure ShrS32(P: PRec); noinline;
begin
  P^.S32 := LongInt(Int64(P^.S32) shr 1);
end;

function ShrLocal(X: ShortInt): LongInt; noinline;
begin
  X := X shr 1;
  Result := X;
end;

{ shr after a zero extension }

procedure ShrU8(P: PRec); noinline;
begin
  P^.U8 := P^.U8 shr 1;
end;

procedure ShrU16(P: PRec; Count: Byte); noinline;
begin
  P^.U16 := P^.U16 shr Count;
end;

procedure ShrU32(P: PRec); noinline;
begin
  P^.U32 := LongWord(QWord(P^.U32) shr 4);
end;

{ sar }

procedure SarS8(P: PRec); noinline;
begin
  P^.S8 := SarLongint(P^.S8, 1);
end;

procedure SarU8(P: PRec); noinline;
begin
  P^.U8 := SarLongint(P^.U8, 1);
end;

procedure SarU16(P: PRec); noinline;
begin
  P^.U16 := SarLongint(P^.U16, 3);
end;

{ shl }

procedure ShlS8(P: PRec; Count: Byte); noinline;
begin
  P^.S8 := ShortInt(P^.S8 shl Count);
end;

procedure ShlU16(P: PRec); noinline;
begin
  P^.U16 := Word(P^.U16 shl 4);
end;

{ a count that is too large for the size of the variable }

procedure ShrU32Far(P: PRec); noinline;
begin
  P^.U32 := LongWord(QWord(P^.U32) shr 40);
end;

procedure ShrU32Count(P: PRec; Count: Byte); noinline;
begin
  P^.U32 := LongWord(QWord(P^.U32) shr Count);
end;

procedure ShlU32Far(P: PRec); noinline;
begin
  P^.U32 := LongWord(QWord(P^.U32) shl 40);
end;

procedure ShlU32Count(P: PRec; Count: Byte); noinline;
begin
  P^.U32 := LongWord(QWord(P^.U32) shl Count);
end;

procedure ShlU8Count(P: PRec; Count: Byte); noinline;
begin
  P^.U8 := Byte(QWord(P^.U8) shl Count);
end;

{ no larger type }

procedure ShrOwn(P: PRec); noinline;
begin
  P^.S32 := P^.S32 shr 1;
  P^.S64 := P^.S64 shr 1;
end;

var
  R: TRec;
begin
  R.S8 := -100;
  ShrS8(@R);
  Check('shr 1, ShortInt', R.S8, -50);
  ShrS8Count(@R, 2);
  Check('shr count, ShortInt', R.S8, -13);
  R.S16 := -1000;
  ShrS16(@R);
  Check('shr 3, SmallInt', R.S16, -125);
  R.S32 := -2;
  ShrS32(@R);
  Check('shr 1, LongInt as Int64', R.S32, -1);
  Check('shr 1, parameter', ShrLocal(-100), -50);

  R.U8 := 200;
  ShrU8(@R);
  Check('shr 1, Byte', R.U8, 100);
  R.U16 := 50000;
  ShrU16(@R, 3);
  Check('shr count, Word', R.U16, 6250);
  ShrU16(@R, 17);
  Check('shr 17, Word', R.U16, 0);
  R.U32 := $80000000;
  ShrU32(@R);
  Check('shr 4, LongWord as QWord', R.U32, $08000000);

  R.S8 := -50;
  SarS8(@R);
  Check('sar 1, ShortInt', R.S8, -25);
  R.U8 := 200;
  SarU8(@R);
  Check('sar 1, Byte', R.U8, 100);
  R.U16 := 50000;
  SarU16(@R);
  Check('sar 3, Word', R.U16, 6250);

  R.S8 := 3;
  ShlS8(@R, 6);
  Check('shl count, ShortInt', R.S8, -64);
  ShlS8(@R, 9);
  Check('shl 9, ShortInt', R.S8, 0);
  R.U16 := $1234;
  ShlU16(@R);
  Check('shl 4, Word', R.U16, $2340);

  R.U32 := $80000000;
  ShrU32Far(@R);
  Check('shr 40, LongWord as QWord', R.U32, 0);
  R.U32 := $80000000;
  ShrU32Count(@R, 33);
  Check('shr count 33, LongWord as QWord', R.U32, 0);
  R.U32 := $80000000;
  ShrU32Count(@R, 31);
  Check('shr count 31, LongWord as QWord', R.U32, 1);
  R.U32 := 1;
  ShlU32Far(@R);
  Check('shl 40, LongWord as QWord', R.U32, 0);
  R.U32 := 1;
  ShlU32Count(@R, 34);
  Check('shl count 34, LongWord as QWord', R.U32, 0);
  R.U8 := 1;
  ShlU8Count(@R, 35);
  Check('shl count 35, Byte as QWord', R.U8, 0);

  R.S32 := -2;
  R.S64 := -2;
  ShrOwn(@R);
  Check('shr 1, LongInt', R.S32, $7FFFFFFF);
  Check('shr 1, Int64', R.S64, High(Int64));

  if Failed then
    halt(1);
  writeln('ok');
end.
