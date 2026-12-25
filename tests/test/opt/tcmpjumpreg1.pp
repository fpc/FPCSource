{ %OPT=-O2 }

{ a register that a comparison reads must keep its value up to the jump that the
  peephole optimizer makes of the comparison (RISC-V) }

{$mode objfpc}

function Smaller(n, k: longword): longword; noinline;
begin
  if (k = 0) or (k = n) then
    exit(1000);
  if k > n - k then
    k := n - k;
  Smaller := k;
end;

function SmallerInt(n, k: longint): longint; noinline;
begin
  if (k = 0) or (k = n) then
    exit(1000);
  if k > n - k then
    k := n - k;
  SmallerInt := k;
end;

function SmallerQ(n, k: qword): qword; noinline;
begin
  if (k = 0) or (k = n) then
    exit(1000);
  if k > n - k then
    k := n - k;
  SmallerQ := k;
end;

begin
  if (Smaller(198, 197) <> 1) or (Smaller(198, 1) <> 1) or (Smaller(198, 0) <> 1000) then
    Halt(1);
  if (SmallerInt(198, 197) <> 1) or (SmallerInt(198, 1) <> 1) or (SmallerInt(198, 198) <> 1000) then
    Halt(2);
  if (SmallerQ(198, 197) <> 1) or (SmallerQ(198, 1) <> 1) then
    Halt(3);
  WriteLn('ok');
end.
