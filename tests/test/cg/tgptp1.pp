{ %cpu=riscv32 }
{ %opt=-O2 }

{ gp (x3) and tp (x4) belong to the platform (the global pointer of linker
  relaxation, the thread pointer), so generated code must not allocate them.
  Mix keeps twenty values live at once, enough to run out of the other
  registers; gp and tp are read before and after the call and must not have
  changed. }

program tgptp1;

{$mode objfpc}

function GetGP: PtrUInt; assembler; nostackframe;
asm
  mv a0, gp
end;

function GetTP: PtrUInt; assembler; nostackframe;
asm
  mv a0, tp
end;

function Mix(p: PLongWord): LongWord; noinline;
var
  a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, q, r, s, t, u: LongWord;
begin
  a := p[0];  b := p[1];  c := p[2];  d := p[3];  e := p[4];
  f := p[5];  g := p[6];  h := p[7];  i := p[8];  j := p[9];
  k := p[10]; l := p[11]; m := p[12]; n := p[13]; o := p[14];
  q := p[15]; r := p[16]; s := p[17]; t := p[18]; u := p[19];
  p[0] := u; p[1] := t; p[2] := s; p[3] := r; p[4] := q;
  p[5] := o; p[6] := n; p[7] := m; p[8] := l; p[9] := k;
  result := (a * b) xor (c * d) xor (e * f) xor (g * h) xor (i * j)
            xor (k + l) xor (m + n) xor (o + q) xor (r + s) xor (t + u);
end;

var
  Data: array[0..19] of LongWord;
  GP, TP: PtrUInt;
  I: LongInt;
  R: LongWord;
begin
  for I := 0 to 19 do
    Data[I] := $A5000000 + LongWord(I) * $010101;
  GP := GetGP;
  TP := GetTP;
  R := Mix(@Data[0]);
  if GetGP <> GP then
    Halt(1);
  if GetTP <> TP then
    Halt(2);
  if R = 0 then
    Halt(3);
end.
