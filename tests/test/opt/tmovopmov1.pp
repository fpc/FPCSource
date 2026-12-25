{ %CPU=i386,x86_64 }
{ %OPT=-O2 }

{ A value is loaded, shifted and stored at the same address, but in another size:
  the shift can only work on the memory itself if the size does not matter. }

program tmovopmov1;

{$mode objfpc}

type
  TValue = record
    case Byte of
      0: (B: Byte);
      1: (W: Word);
      2: (L: LongWord);
      3: (Q: QWord);
  end;
  PValue = ^TValue;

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

procedure ShrLongToByte(P: PValue); noinline;
begin
  P^.B := Byte(P^.L shr 4);
end;

procedure ShrLongToWord(P: PValue; Count: Byte); noinline;
begin
  P^.W := Word(P^.L shr Count);
end;

procedure ShrQWordToLong(P: PValue); noinline;
begin
  P^.L := LongWord(P^.Q shr 4);
end;

procedure SarLongToWord(P: PValue); noinline;
begin
  P^.W := Word(SarLongint(LongInt(P^.L), 8));
end;

procedure ShlQWordToLong(P: PValue); noinline;
begin
  P^.L := LongWord(P^.Q shl 40);
end;

procedure ShlQWordToLongCount(P: PValue; Count: Byte); noinline;
begin
  P^.L := LongWord(P^.Q shl Count);
end;

procedure ShlLongToWord(P: PValue); noinline;
begin
  P^.W := Word(P^.L shl 4);
end;

procedure AddLongToWord(P: PValue); noinline;
begin
  P^.W := Word(P^.L + $10001);
end;

{ the count of a shift stays an 8-bit register }

procedure ShrWord(P: PValue; Count: Byte); noinline;
begin
  P^.W := P^.W shr Count;
end;

procedure ShlWord(P: PValue; Count: Byte); noinline;
begin
  P^.W := Word(P^.W shl Count);
end;

const
  Start = QWord($123456789ABCDEF0);
var
  V: TValue;
begin
  V.Q := Start;
  ShrLongToByte(@V);
  Check('shr 4, LongWord to Byte', V.Q, QWord($123456789ABCDEEF));
  V.Q := Start;
  ShrLongToWord(@V, 12);
  Check('shr 12, LongWord to Word', V.Q, QWord($123456789ABCABCD));
  V.Q := Start;
  ShrQWordToLong(@V);
  Check('shr 4, QWord to LongWord', V.Q, QWord($1234567889ABCDEF));
  V.Q := Start;
  SarLongToWord(@V);
  Check('sar 8, LongWord to Word', V.Q, QWord($123456789ABCBCDE));
  V.Q := Start;
  ShlQWordToLong(@V);
  Check('shl 40, QWord to LongWord', V.Q, QWord($1234567800000000));
  V.Q := Start;
  ShlQWordToLongCount(@V, 36);
  Check('shl 36, QWord to LongWord', V.Q, QWord($1234567800000000));
  V.Q := Start;
  ShlLongToWord(@V);
  Check('shl 4, LongWord to Word', V.Q, QWord($123456789ABCEF00));
  V.Q := Start;
  AddLongToWord(@V);
  Check('add, LongWord to Word', V.Q, QWord($123456789ABCDEF1));
  V.Q := Start;
  ShrWord(@V, 4);
  Check('shr count, Word', V.Q, QWord($123456789ABC0DEF));
  V.Q := Start;
  ShlWord(@V, 4);
  Check('shl count, Word', V.Q, QWord($123456789ABCEF00));
  if Failed then
    halt(1);
  writeln('ok');
end.
