{ %cpu=riscv32,riscv64 }

{ The RISC-V calling convention wants the stack pointer at a multiple of 16 at
  the entry of every routine. Checks it for frames of many sizes, and that the
  frames still work }
program tstackalign1;

{$mode objfpc}

function StackPointer: ptruint; assembler; nostackframe;
asm
  addi a0, sp, 0
end;

procedure Check(const aName: shortstring; aSize: longint; aStackPointer: ptruint);
begin
  if aStackPointer and 15<>0 then
    begin
      writeln(aName, ', ', aSize, ' bytes of locals: stack pointer mod 16 is ', aStackPointer and 15);
      ExitCode:=1;
    end;
end;

procedure CheckData(aData: pbyte; aSize: longint; aValue: byte);
var
  lIdx: longint;
begin
  for lIdx:=0 to aSize-1 do
    if aData[lIdx]<>aValue then
      begin
        writeln(aSize, ' bytes of locals: byte ', lIdx, ' is wrong');
        halt(2);
      end;
end;

generic procedure CheckFrame<T>(aValue: byte);
var
  lData: T;
begin
  FillChar(lData, SizeOf(lData), aValue);
  Check('procedure', SizeOf(lData), StackPointer);
  CheckData(@lData, SizeOf(lData), aValue);
end;

{ calls nothing, and its frame is too large for one instruction }
function LargeLeaf(aIndex: longint): longint;
var
  lData: array[0..9999] of longint;
  lIdx: longint;
begin
  for lIdx:=0 to high(lData) do
    lData[lIdx]:=lIdx xor aIndex;
  LargeLeaf:=lData[aIndex]+lData[high(lData)];
end;

type
  T1 = array[1..1] of byte;
  T8 = array[1..8] of byte;
  T16 = array[1..16] of byte;
  T24 = array[1..24] of byte;
  T32 = array[1..32] of byte;
  T1896 = array[1..1896] of byte;
  T1904 = array[1..1904] of byte;
  T1912 = array[1..1912] of byte;
  T1920 = array[1..1920] of byte;
  T1928 = array[1..1928] of byte;
  T1936 = array[1..1936] of byte;
  T1952 = array[1..1952] of byte;
  T1960 = array[1..1960] of byte;
  T1968 = array[1..1968] of byte;
  T1976 = array[1..1976] of byte;
  T1984 = array[1..1984] of byte;
  T4088 = array[1..4088] of byte;
  T40000 = array[1..40000] of byte;

begin
  Check('main program', 0, StackPointer);
  specialize CheckFrame<T1>(1);
  specialize CheckFrame<T8>(2);
  specialize CheckFrame<T16>(3);
  specialize CheckFrame<T24>(4);
  specialize CheckFrame<T32>(5);
  specialize CheckFrame<T1896>(6);
  specialize CheckFrame<T1904>(7);
  specialize CheckFrame<T1912>(8);
  specialize CheckFrame<T1920>(9);
  specialize CheckFrame<T1928>(10);
  specialize CheckFrame<T1936>(11);
  specialize CheckFrame<T1952>(12);
  specialize CheckFrame<T1960>(13);
  specialize CheckFrame<T1968>(14);
  specialize CheckFrame<T1976>(15);
  specialize CheckFrame<T1984>(16);
  specialize CheckFrame<T4088>(17);
  specialize CheckFrame<T40000>(18);
  if LargeLeaf(5)<>9999 xor 5 then
    begin
      writeln('LargeLeaf: ', LargeLeaf(5));
      halt(3);
    end;
  if ExitCode=0 then
    writeln('ok');
end.
