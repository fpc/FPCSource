{ %OPT=-O3 }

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

{ the result of the comparison is still needed after the jump }
function ZeroFlag(x: longint; out flag: boolean): longint; noinline;
var
  b: boolean;
begin
  b := x = 0;
  flag := b;
  if b then
    ZeroFlag := 5
  else
    ZeroFlag := ord(b) + x;
end;

function NegativeFlag(x: int64): longint; noinline;
var
  b: boolean;
begin
  b := x < 0;
  if b then
    NegativeFlag := 10 + ord(b)
  else
    NegativeFlag := 20 + ord(b);
end;

{ the result of the comparison is needed at the target of a jump backwards }
function CountZeros(p: pbyte): longint; noinline;
var
  b: boolean;
begin
  CountZeros := 0;
  b := false;
  repeat
    if b then
      inc(CountZeros);
    b := p^ = 0;
    inc(p);
  until p^ = 255;
  if b then
    inc(CountZeros, 100);
end;

{ the comparison that ends the loop is read at its start }
function CountUntilZero(p: plongword): longint; noinline;
var
  b: boolean;
begin
  CountUntilZero := 0;
  b := false;
  repeat
    if b then
      inc(CountUntilZero);
    b := p^ <> 0;
    inc(p);
  until not b;
end;

function CountZerosFirst(p: plongword): longint; noinline;
var
  b: boolean;
begin
  CountZerosFirst := 0;
  b := false;
  repeat
    if b then
      inc(CountZerosFirst);
    b := p^ = 0;
    inc(p);
  until not b;
end;

function CountNegative(p: plongint): longint; noinline;
var
  b: boolean;
begin
  CountNegative := 0;
  b := false;
  repeat
    if b then
      inc(CountNegative);
    b := p^ < 0;
    inc(p);
  until not b;
end;

function CountLess(p: plongint; limit: longint): longint; noinline;
var
  b: boolean;
begin
  CountLess := 0;
  b := false;
  repeat
    if b then
      inc(CountLess);
    b := p^ < limit;
    inc(p);
  until not b;
end;

{ comparisons with zero }
function CompareZero(i: longint; u: longword; q: qword; p: pointer): longint; noinline;
begin
  CompareZero := 0;
  if i < 0 then
    inc(CompareZero, 1);
  if i >= 0 then
    inc(CompareZero, 2);
  if i > 0 then
    inc(CompareZero, 4);
  if i <= 0 then
    inc(CompareZero, 8);
  if u > 0 then
    inc(CompareZero, 16);
  if u <= 0 then
    inc(CompareZero, 32);
  if q > 0 then
    inc(CompareZero, 64);
  if q = 0 then
    inc(CompareZero, 128);
  if p <> nil then
    inc(CompareZero, 256);
  if not assigned(p) then
    inc(CompareZero, 512);
end;

{ the difference of two registers compared with zero }
function CompareDiff(a, b: qword): longint; noinline;
begin
  CompareDiff := 0;
  if a - b = 0 then
    inc(CompareDiff, 1);
  if a - b <> 0 then
    inc(CompareDiff, 2);
  if a - b > 0 then
    inc(CompareDiff, 4);
  if a = b then
    inc(CompareDiff, 8);
end;

const
  bytes: array[0..5] of byte = (0, 1, 0, 0, 0, 255);
  nonzeros: array[0..3] of longword = (1, $80000000, 3, 0);
  zeros: array[0..3] of longword = (0, 0, 0, 1);
  negatives: array[0..3] of longint = (-1, low(longint), -3, 0);

var
  flag: boolean;

begin
  if (Smaller(198, 197) <> 1) or (Smaller(198, 1) <> 1) or (Smaller(198, 0) <> 1000) then
    Halt(1);
  if (SmallerInt(198, 197) <> 1) or (SmallerInt(198, 1) <> 1) or (SmallerInt(198, 198) <> 1000) then
    Halt(2);
  if (SmallerQ(198, 197) <> 1) or (SmallerQ(198, 1) <> 1) then
    Halt(3);
  if (ZeroFlag(0, flag) <> 5) or not flag or (ZeroFlag(7, flag) <> 7) or flag then
    Halt(4);
  if (NegativeFlag(-1) <> 11) or (NegativeFlag(0) <> 20) or (NegativeFlag(1) <> 20) then
    Halt(5);
  if CountZeros(@bytes) <> 103 then
    Halt(6);
  if (CountUntilZero(@nonzeros) <> 3) or (CountZerosFirst(@zeros) <> 3) or
     (CountNegative(@negatives) <> 3) or (CountLess(@negatives, -1) <> 0) or
     (CountLess(@negatives, 0) <> 3) then
    Halt(9);
  if (CompareZero(0, 0, 0, nil) <> 2 + 8 + 32 + 128 + 512) or
     (CompareZero(-1, $80000000, qword(1) shl 63, @flag) <> 1 + 8 + 16 + 64 + 256) or
     (CompareZero(1, 1, qword(1) shl 32, @flag) <> 2 + 4 + 16 + 64 + 256) then
    Halt(7);
  if (CompareDiff(5, 5) <> 1 + 8) or (CompareDiff(5, 6) <> 2 + 4) or
     (CompareDiff(qword(1) shl 32, 0) <> 2 + 4) then
    Halt(8);
  WriteLn('ok');
end.
