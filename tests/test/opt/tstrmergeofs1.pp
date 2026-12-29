{ %opt=-O2 }

{ Byte constants written to a stack temporary are merged into wider writes.
  A word write needs an offset that is a multiple of 4: with a frame past 256 bytes,
  aarch64 cannot encode a word write at an offset that is only even, and the
  program did not assemble.
  Two word stores are merged only if no store between them can write the same
  place. If the last constant is used again, its register has to hold it. }

program tstrmergeofs1;

{$mode objfpc}

type
  TBig = record
    a: array[0..535] of byte;
  end;

const
  cZeroSecond: array[0..10] of byte = ($D5, $00, $A1, $88, $77, $66, $55, $44, $33, $22, $11);
  cZeroFirst: array[0..10] of byte = ($00, $11, $22, $33, $44, $55, $66, $77, $88, $99, $AA);
  cZeroTwo: array[0..10] of byte = ($00, $00, $33, $44, $55, $66, $77, $88, $99, $AA, $BB);
  cNoZero: array[0..14] of byte = ($01, $02, $03, $04, $05, $06, $07, $08, $09, $0A, $0B, $0C, $0D, $0E, $0F);

procedure CheckBytes(const aGot, aWant: array of byte; aCode: longint);
var
  i: longint;
begin
  if Length(aGot) <> Length(aWant) then
    begin
      writeln('failed ', aCode, ': length ', Length(aGot), ', expected ', Length(aWant));
      halt(aCode);
    end;
  for i := 0 to High(aWant) do
    if aGot[i] <> aWant[i] then
      begin
        writeln('failed ', aCode, ': byte ', i, ' is ', aGot[i], ', expected ', aWant[i]);
        halt(aCode);
      end;
end;

procedure Fill(out aBig: TBig);
begin
  FillChar(aBig, SizeOf(aBig), 1);
end;

procedure CheckBig(const aBig: TBig; aCode: longint);
var
  i: longint;
begin
  for i := 0 to High(aBig.a) do
    if aBig.a[i] <> 1 then
      begin
        writeln('failed ', aCode, ': the record''s byte ', i, ' changed');
        halt(aCode);
      end;
end;

procedure ZeroSecond;
var
  lBig: TBig;
begin
  Fill(lBig);
  CheckBytes([$D5, $00, $A1, $88, $77, $66, $55, $44, $33, $22, $11], cZeroSecond, 1);
  CheckBig(lBig, 2);
end;

procedure ZeroFirst;
var
  lBig: TBig;
begin
  Fill(lBig);
  CheckBytes([$00, $11, $22, $33, $44, $55, $66, $77, $88, $99, $AA], cZeroFirst, 3);
  CheckBig(lBig, 4);
end;

procedure ZeroTwo;
var
  lBig: TBig;
begin
  Fill(lBig);
  CheckBytes([$00, $00, $33, $44, $55, $66, $77, $88, $99, $AA, $BB], cZeroTwo, 5);
  CheckBig(lBig, 6);
end;

procedure NoZero;
var
  lBig: TBig;
begin
  Fill(lBig);
  CheckBytes([$01, $02, $03, $04, $05, $06, $07, $08, $09, $0A, $0B, $0C, $0D, $0E, $0F], cNoZero, 7);
  CheckBig(lBig, 8);
end;

procedure SmallFrame;
begin
  CheckBytes([$D5, $00, $A1, $88, $77, $66, $55, $44, $33, $22, $11], cZeroSecond, 9);
  CheckBytes([$00, $11, $22, $33, $44, $55, $66, $77, $88, $99, $AA], cZeroFirst, 10);
end;

procedure StoreThree(p, q: plongword; a, b: longword);
begin
  p[0] := a;
  q[0] := a;
  p[1] := b;
end;

procedure SamePlace;
var
  lWords: array[0..1] of longword;
begin
  StoreThree(@lWords[0], @lWords[1], 1, 2);
  if (lWords[0] <> 1) or (lWords[1] <> 2) then
    halt(11);
end;

function LastUsedAgain(p: PByte; n: LongInt): LongInt; noinline;
var
  r: Byte;
begin
  p[0] := 1;
  p[1] := 2;
  p[2] := 3;
  r := 4;
  p[3] := r;
  while n > 0 do
    begin
      p[4 + n] := r;
      Dec(n);
    end;
  Result := r;
end;

var
  Buf: array[0..7] of Byte;

begin
  if (LastUsedAgain(@Buf[0], 2) <> 4) or (Buf[3] <> 4) or (Buf[6] <> 4) then
    begin
      writeln('last constant used again: ', Buf[3], ' ', Buf[6]);
      halt(100);
    end;
  ZeroSecond;
  ZeroFirst;
  ZeroTwo;
  NoZero;
  SmallFrame;
  SamePlace;
  writeln('ok');
end.
