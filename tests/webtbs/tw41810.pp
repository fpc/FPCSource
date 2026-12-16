{ %CPU=i386,x86_64 }
{ %OPT=-O2 -OpZEN }

{$mode objfpc}

program tw41810;

var
  RedFlag: Boolean;

procedure Fail(const Name: string; InputVal, Got, Expected: QWord); noinline;
begin
  Writeln(Name, ' failed with input: $', HexStr(InputVal, 16),
    ' got: ', Got, ' expected: ', Expected);
  RedFlag := True;
end;

function TestBsfByte: SizeUInt; noinline;
var
  k, nr: SizeUInt;
  msk: Byte;
begin
  k := 1024;
  msk := 1;
  for nr := 0 to SizeOf(msk) * 8 do
  begin
    k := BsfByte(msk);
    if ((msk = 0) and (k <> $ff)) or ((msk <> 0) and (k <> nr)) then
      Fail('BsfByte', msk, k, nr);
    k := Bsf(msk);
    if ((msk = 0) and (k <> $ff)) or ((msk <> 0) and (k <> nr)) then
      Fail('Bsf(Byte)', msk, k, nr);
    msk := msk shl 1;
  end;
  Result := k;
end;

function TestBsrByte: SizeUInt; noinline;
var
  k, nr: SizeUInt;
  msk: Byte;
begin
  k := 1024;
  msk := 1;
  for nr := 0 to SizeOf(msk) * 8 do
  begin
    k := BsrByte(msk);
    if ((msk = 0) and (k <> $ff)) or ((msk <> 0) and (k <> nr)) then
      Fail('BsrByte', msk, k, nr);
    k := Bsr(msk);
    if ((msk = 0) and (k <> $ff)) or ((msk <> 0) and (k <> nr)) then
      Fail('Bsr(Byte)', msk, k, nr);
    msk := msk shl 1;
  end;
  Result := k;
end;

function TestBsfWord: SizeUInt; noinline;
var
  k, nr: SizeUInt;
  msk: Word;
begin
  k := 1024;
  msk := 1;
  for nr := 0 to SizeOf(msk) * 8 do
  begin
    k := BsfWord(msk);
    if ((msk = 0) and (k <> $ff)) or ((msk <> 0) and (k <> nr)) then
      Fail('BsfWord', msk, k, nr);
    k := Bsf(msk);
    if ((msk = 0) and (k <> $ff)) or ((msk <> 0) and (k <> nr)) then
      Fail('Bsf(Word)', msk, k, nr);
    msk := msk shl 1;
  end;
  Result := k;
end;

function TestBsrWord: SizeUInt; noinline;
var
  k, nr: SizeUInt;
  msk: Word;
begin
  k := 1024;
  msk := 1;
  for nr := 0 to SizeOf(msk) * 8 do
  begin
    k := BsrWord(msk);
    if ((msk = 0) and (k <> $ff)) or ((msk <> 0) and (k <> nr)) then
      Fail('BsrWord', msk, k, nr);
    k := Bsr(msk);
    if ((msk = 0) and (k <> $ff)) or ((msk <> 0) and (k <> nr)) then
      Fail('Bsr(Word)', msk, k, nr);
    msk := msk shl 1;
  end;
  Result := k;
end;

function TestBsfDWord: LongWord; noinline;
var
  k, nr: LongWord;
  msk: LongWord;
begin
  k := 1024;
  msk := 1;
  for nr := 0 to SizeOf(msk) * 8 do
  begin
    k := BsfDWord(msk);
    if ((msk = 0) and (k <> $ff)) or ((msk <> 0) and (k <> nr)) then
      Fail('BsfDWord', msk, k, nr);
    k := Bsf(msk);
    if ((msk = 0) and (k <> $ff)) or ((msk <> 0) and (k <> nr)) then
      Fail('Bsf(DWord)', msk, k, nr);
    msk := msk shl 1;
  end;
  Result := k;
end;

function TestBsrDWord: LongWord; noinline;
var
  k, nr: LongWord;
  msk: LongWord;
begin
  k := 1024;
  msk := 1;
  for nr := 0 to SizeOf(msk) * 8 do
  begin
    k := BsrDWord(msk);
    if ((msk = 0) and (k <> $ff)) or ((msk <> 0) and (k <> nr)) then
      Fail('BsrDWord', msk, k, nr);
    k := Bsr(msk);
    if ((msk = 0) and (k <> $ff)) or ((msk <> 0) and (k <> nr)) then
      Fail('Bsr(DWord)', msk, k, nr);
    msk := msk shl 1;
  end;
  Result := k;
end;

function TestBsfDWordToQWord: QWord; noinline;
var
  k: QWord;
  nr, msk: LongWord;
begin
  k := $123456789abcdef0;
  msk := 1;
  for nr := 0 to SizeOf(msk) * 8 do
  begin
    k := $123456789abcdef0;
    k := BsfDWord(msk);
    if ((msk = 0) and (k <> $ff)) or ((msk <> 0) and (k <> nr)) then
      Fail('BsfDWord->QWord', msk, k, nr);
    k := $123456789abcdef0;
    k := BsrDWord(msk);
    if ((msk = 0) and (k <> $ff)) or ((msk <> 0) and (k <> nr)) then
      Fail('BsrDWord->QWord', msk, k, nr);
    msk := msk shl 1;
  end;
  Result := k;
end;

function TestBsfQWordNarrow: LongWord; noinline;
var
  k, nr: LongWord;
  msk: QWord;
begin
  k := 1024;
  msk := 1;
  for nr := 0 to SizeOf(msk) * 8 do
  begin
    k := BsfQWord(msk);
    if ((msk = 0) and (k <> $ff)) or ((msk <> 0) and (k <> nr)) then
      Fail('BsfQWord(narrow)', msk, k, nr);
    k := BsrQWord(msk);
    if ((msk = 0) and (k <> $ff)) or ((msk <> 0) and (k <> nr)) then
      Fail('BsrQWord(narrow)', msk, k, nr);
    msk := msk shl 1;
  end;
  Result := k;
end;

function TestBsfQWordWide: SizeUInt; noinline;
var
  k, nr: SizeUInt;
  msk: QWord;
begin
  k := 1024;
  msk := 1;
  for nr := 0 to SizeOf(msk) * 8 do
  begin
    k := BsfQWord(msk);
    if ((msk = 0) and (k <> $ff)) or ((msk <> 0) and (k <> nr)) then
      Fail('BsfQWord(wide)', msk, k, nr);
    k := Bsf(msk);
    if ((msk = 0) and (k <> $ff)) or ((msk <> 0) and (k <> nr)) then
      Fail('Bsf(QWord)', msk, k, nr);
    msk := msk shl 1;
  end;
  Result := k;
end;

function TestBsrQWordWide: SizeUInt; noinline;
var
  k, nr: SizeUInt;
  msk: QWord;
begin
  k := 1024;
  msk := 1;
  for nr := 0 to SizeOf(msk) * 8 do
  begin
    k := BsrQWord(msk);
    if ((msk = 0) and (k <> $ff)) or ((msk <> 0) and (k <> nr)) then
      Fail('BsrQWord(wide)', msk, k, nr);
    k := Bsr(msk);
    if ((msk = 0) and (k <> $ff)) or ((msk <> 0) and (k <> nr)) then
      Fail('Bsr(QWord)', msk, k, nr);
    msk := msk shl 1;
  end;
  Result := k;
end;

procedure TestMultiBitAndInPlace(ZeroVal, MultiD: DWord; MultiQ: QWord); noinline;
var
  b: Byte;
  w: Word;
  d: DWord;
  q: QWord;
begin
  { Multi-bit masks where BSF <> BSR }
  if BsfDWord(MultiD) <> 3 then
    Fail('BsfDWord(multi)', MultiD, BsfDWord(MultiD), 3);
  if BsrDWord(MultiD) <> 29 then
    Fail('BsrDWord(multi)', MultiD, BsrDWord(MultiD), 29);
  if BsfQWord(MultiQ) <> 5 then
    Fail('BsfQWord(multi)', MultiQ, BsfQWord(MultiQ), 5);
  if BsrQWord(MultiQ) <> 61 then
    Fail('BsrQWord(multi)', MultiQ, BsrQWord(MultiQ), 61);

  { Known non-zero (not_zero = true path) }
  if BsfDWord(ZeroVal or 1) <> 0 then
    Fail('BsfDWord(or 1)', ZeroVal or 1, BsfDWord(ZeroVal or 1), 0);
  if BsrDWord(ZeroVal or (DWord(1) shl 31)) <> 31 then
    Fail('BsrDWord(or bit31)', ZeroVal or (DWord(1) shl 31),
      BsrDWord(ZeroVal or (DWord(1) shl 31)), 31);
  if BsfQWord(QWord(ZeroVal) or 1) <> 0 then
    Fail('BsfQWord(or 1)', QWord(ZeroVal) or 1, BsfQWord(QWord(ZeroVal) or 1), 0);
  if BsrQWord(QWord(ZeroVal) or (QWord(1) shl 63)) <> 63 then
    Fail('BsrQWord(or bit63)', QWord(ZeroVal) or (QWord(1) shl 63),
      BsrQWord(QWord(ZeroVal) or (QWord(1) shl 63)), 63);

  { In-place self-assignment with 0 }
  b := Byte(ZeroVal);
  b := BsfByte(b);
  if b <> $ff then
    Fail('BsfByte(inplace 0)', 0, b, $ff);

  b := Byte(ZeroVal);
  b := BsrByte(b);
  if b <> $ff then
    Fail('BsrByte(inplace 0)', 0, b, $ff);

  w := Word(ZeroVal);
  w := BsfWord(w);
  if w <> $ff then
    Fail('BsfWord(inplace 0)', 0, w, $ff);

  w := Word(ZeroVal);
  w := BsrWord(w);
  if w <> $ff then
    Fail('BsrWord(inplace 0)', 0, w, $ff);

  d := ZeroVal;
  d := BsfDWord(d);
  if d <> $ff then
    Fail('BsfDWord(inplace 0)', 0, d, $ff);

  d := ZeroVal;
  d := BsrDWord(d);
  if d <> $ff then
    Fail('BsrDWord(inplace 0)', 0, d, $ff);

  q := ZeroVal;
  q := BsfQWord(q);
  if q <> $ff then
    Fail('BsfQWord(inplace 0)', 0, q, $ff);

  q := ZeroVal;
  q := BsrQWord(q);
  if q <> $ff then
    Fail('BsrQWord(inplace 0)', 0, q, $ff);
end;

{ Register-pressure spilling tests with zero and non-zero inputs }
var
  g: array[0..15] of SizeUInt;
  gx: SizeUInt;

function TestSpillBsf(p, n: SizeUInt): SizeUInt; noinline;
var
  i, t, l0, l1, l2, l3, l4, l5, l6, l7, l8, l9, l10, l11, l12, l13, l14, l15: SizeUInt;
begin
  l0 := p * 3; l1 := p * 5; l2 := p * 7; l3 := p * 11;
  l4 := p * 13; l5 := p * 17; l6 := p * 19; l7 := p * 23;
  l8 := p * 29; l9 := p * 31; l10 := p * 37; l11 := p * 41;
  l12 := p * 43; l13 := p * 47; l14 := p * 53; l15 := p * 59;
{$ifdef cpu64}
  t := BsfQWord(gx);
{$else cpu64}
  t := BsfDWord(gx);
{$endif cpu64}
  for i := 1 to n do
  begin
    l0 := l0 + l1; l1 := l1 + l2; l2 := l2 + l3; l3 := l3 + l4;
    l4 := l4 + l5; l5 := l5 + l6; l6 := l6 + l7; l7 := l7 + l8;
    l8 := l8 + l9; l9 := l9 + l10; l10 := l10 + l11; l11 := l11 + l12;
    l12 := l12 + l13; l13 := l13 + l14; l14 := l14 + l15; l15 := l15 + l0;
  end;
  Result := t +
    (l0 xor g[0]) + (l1 xor g[1]) + (l2 xor g[2]) + (l3 xor g[3]) +
    (l4 xor g[4]) + (l5 xor g[5]) + (l6 xor g[6]) + (l7 xor g[7]) +
    (l8 xor g[8]) + (l9 xor g[9]) + (l10 xor g[10]) + (l11 xor g[11]) +
    (l12 xor g[12]) + (l13 xor g[13]) + (l14 xor g[14]) + (l15 xor g[15]);
end;

function TestSpillBsr(p, n: SizeUInt): SizeUInt; noinline;
var
  i, t, l0, l1, l2, l3, l4, l5, l6, l7, l8, l9, l10, l11, l12, l13, l14, l15: SizeUInt;
begin
  l0 := p * 3; l1 := p * 5; l2 := p * 7; l3 := p * 11;
  l4 := p * 13; l5 := p * 17; l6 := p * 19; l7 := p * 23;
  l8 := p * 29; l9 := p * 31; l10 := p * 37; l11 := p * 41;
  l12 := p * 43; l13 := p * 47; l14 := p * 53; l15 := p * 59;
{$ifdef cpu64}
  t := BsrQWord(gx);
{$else cpu64}
  t := BsrDWord(gx);
{$endif cpu64}
  for i := 1 to n do
  begin
    l0 := l0 + l1; l1 := l1 + l2; l2 := l2 + l3; l3 := l3 + l4;
    l4 := l4 + l5; l5 := l5 + l6; l6 := l6 + l7; l7 := l7 + l8;
    l8 := l8 + l9; l9 := l9 + l10; l10 := l10 + l11; l11 := l11 + l12;
    l12 := l12 + l13; l13 := l13 + l14; l14 := l14 + l15; l15 := l15 + l0;
  end;
  Result := t +
    (l0 xor g[0]) + (l1 xor g[1]) + (l2 xor g[2]) + (l3 xor g[3]) +
    (l4 xor g[4]) + (l5 xor g[5]) + (l6 xor g[6]) + (l7 xor g[7]) +
    (l8 xor g[8]) + (l9 xor g[9]) + (l10 xor g[10]) + (l11 xor g[11]) +
    (l12 xor g[12]) + (l13 xor g[13]) + (l14 xor g[14]) + (l15 xor g[15]);
end;

function TestSpillRef(p, n: SizeUInt): SizeUInt; noinline;
var
  i, l0, l1, l2, l3, l4, l5, l6, l7, l8, l9, l10, l11, l12, l13, l14, l15: SizeUInt;
begin
  l0 := p * 3; l1 := p * 5; l2 := p * 7; l3 := p * 11;
  l4 := p * 13; l5 := p * 17; l6 := p * 19; l7 := p * 23;
  l8 := p * 29; l9 := p * 31; l10 := p * 37; l11 := p * 41;
  l12 := p * 43; l13 := p * 47; l14 := p * 53; l15 := p * 59;
  for i := 1 to n do
  begin
    l0 := l0 + l1; l1 := l1 + l2; l2 := l2 + l3; l3 := l3 + l4;
    l4 := l4 + l5; l5 := l5 + l6; l6 := l6 + l7; l7 := l7 + l8;
    l8 := l8 + l9; l9 := l9 + l10; l10 := l10 + l11; l11 := l11 + l12;
    l12 := l12 + l13; l13 := l13 + l14; l14 := l14 + l15; l15 := l15 + l0;
  end;
  Result :=
    (l0 xor g[0]) + (l1 xor g[1]) + (l2 xor g[2]) + (l3 xor g[3]) +
    (l4 xor g[4]) + (l5 xor g[5]) + (l6 xor g[6]) + (l7 xor g[7]) +
    (l8 xor g[8]) + (l9 xor g[9]) + (l10 xor g[10]) + (l11 xor g[11]) +
    (l12 xor g[12]) + (l13 xor g[13]) + (l14 xor g[14]) + (l15 xor g[15]);
end;

var
  i: LongInt;
  refVal, gotVal: SizeUInt;
begin
  RedFlag := False;

  if TestBsfByte <> $ff then
    Fail('TestBsfByte return', 0, TestBsfByte, $ff);
  if TestBsrByte <> $ff then
    Fail('TestBsrByte return', 0, TestBsrByte, $ff);
  if TestBsfWord <> $ff then
    Fail('TestBsfWord return', 0, TestBsfWord, $ff);
  if TestBsrWord <> $ff then
    Fail('TestBsrWord return', 0, TestBsrWord, $ff);
  if TestBsfDWord <> $ff then
    Fail('TestBsfDWord return', 0, TestBsfDWord, $ff);
  if TestBsrDWord <> $ff then
    Fail('TestBsrDWord return', 0, TestBsrDWord, $ff);
  if TestBsfDWordToQWord <> $ff then
    Fail('TestBsfDWordToQWord return', 0, TestBsfDWordToQWord, $ff);
  if TestBsfQWordNarrow <> $ff then
    Fail('TestBsfQWordNarrow return', 0, TestBsfQWordNarrow, $ff);
  if TestBsfQWordWide <> $ff then
    Fail('TestBsfQWordWide return', 0, TestBsfQWordWide, $ff);
  if TestBsrQWordWide <> $ff then
    Fail('TestBsrQWordWide return', 0, TestBsrQWordWide, $ff);

  TestMultiBitAndInPlace(0, (DWord(1) shl 3) or (DWord(1) shl 29),
    (QWord(1) shl 5) or (QWord(1) shl 61));

  for i := Low(g) to High(g) do
    g[i] := SizeUInt(i) * 1234567;
  refVal := TestSpillRef(1, 10);

  gx := 0;
  gotVal := TestSpillBsf(1, 10);
  if gotVal <> refVal + $ff then
    Fail('TestSpillBsf(0)', gx, gotVal - refVal, $ff);
  gotVal := TestSpillBsr(1, 10);
  if gotVal <> refVal + $ff then
    Fail('TestSpillBsr(0)', gx, gotVal - refVal, $ff);

  gx := $108;
  gotVal := TestSpillBsf(1, 10);
  if gotVal <> refVal + 3 then
    Fail('TestSpillBsf($108)', gx, gotVal - refVal, 3);
  gotVal := TestSpillBsr(1, 10);
  if gotVal <> refVal + 8 then
    Fail('TestSpillBsr($108)', gx, gotVal - refVal, 8);

  if RedFlag then
    Halt(1);
  Writeln('Ok');
end.
