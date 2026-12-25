{ %CPU=i386,x86_64 }
{ %OPT=-O2 }

{ A variable of 8 or 16 bits that is loaded, shifted and stored again: the shift
  can work on the variable itself only if it does not move bits of the sign
  extension into it. }

program tmovxshift1;

{$mode objfpc}

type
  TRec = record
    S8: ShortInt;
    U8: Byte;
    S16: SmallInt;
    U16: Word;
  end;
  PRec = ^TRec;

var
  Failed: Boolean;

procedure Check(const Name: ShortString; Value, Expected: LongInt);
begin
  if Value <> Expected then
    begin
      writeln('wrong: ', Name, ' ', Value, ', expected ', Expected);
      Failed := True;
    end;
end;

procedure ShrS8(P: PRec); noinline;
begin
  P^.S8 := P^.S8 shr 1;
end;

procedure ShrS16(P: PRec); noinline;
begin
  P^.S16 := P^.S16 shr 3;
end;

procedure ShrU8(P: PRec); noinline;
begin
  P^.U8 := P^.U8 shr 1;
end;

procedure ShrU16(P: PRec); noinline;
begin
  P^.U16 := P^.U16 shr 3;
end;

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

procedure AddS8(P: PRec); noinline;
begin
  P^.S8 := P^.S8 + 3;
end;

function LocalS8(X: ShortInt): LongInt; noinline;
begin
  X := X shr 1;
  Result := X;
end;

var
  R: TRec;
begin
  R.S8 := -100;
  R.U8 := 200;
  R.S16 := -1000;
  R.U16 := 50000;
  ShrS8(@R);
  Check('shr, ShortInt', R.S8, -50);
  ShrS16(@R);
  Check('shr, SmallInt', R.S16, -125);
  ShrU8(@R);
  Check('shr, Byte', R.U8, 100);
  ShrU16(@R);
  Check('shr, Word', R.U16, 6250);
  SarS8(@R);
  Check('sar, ShortInt', R.S8, -25);
  R.U8 := 200;
  R.U16 := 50000;
  SarU8(@R);
  Check('sar, Byte', R.U8, 100);
  SarU16(@R);
  Check('sar, Word', R.U16, 6250);
  AddS8(@R);
  Check('add, ShortInt', R.S8, -22);
  Check('shr, parameter', LocalS8(-100), -50);
  if Failed then
    halt(1);
  writeln('ok');
end.
