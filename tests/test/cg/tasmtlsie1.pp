{ %CPU=riscv64 }
{ %TARGET=linux }
{ la.tls.ie and mv in the inline assembler of a routine in which the compiler has
  to spill registers }
program tasmtlsie1;

{$mode objfpc}

{ cthreads uses the instruction only if this is defined }
{$ifndef FPC_HAS_LA_TLS_IE}
{$error FPC_HAS_LA_TLS_IE is not defined}
{$endif}

{ the C library sets up the thread local storage }
{$linklib c}

{$macro on}
{ every level keeps its left operand in a register while it computes the right one }
{$define deep:=
  (n+1) shl ((n+2) shl ((n+3) shl ((n+4) shl ((n+5) shl ((n+6) shl ((n+7) shl ((n+8) shl
  ((n+9) shl ((n+10) shl ((n+11) shl ((n+12) shl ((n+13) shl ((n+14) shl ((n+15) shl ((n+16) shl
  ((n+17) shl ((n+18) shl ((n+19) shl ((n+20) shl ((n+21) shl ((n+22) shl ((n+23) shl ((n+24) shl
  ((n+25) shl ((n+26) shl ((n+27) shl ((n+28) shl ((n+29) shl ((n+30) shl ((n+31) shl ((n+32) shl
  (n+33))))))))))))))))))))))))))))))))}

function threadslot(n: longint; out slot: pint64): longint; noinline;
var
  address: pint64;
begin
  asm
    la.tls.ie a0,.LSlot
    add a0,a0,tp
    mv a1,a0
    sd a1,address
    .section ".tbss"
    .balign 8
  .LSlot:
    .quad 0
    .text
  end ['a0','a1'];
  slot:=address;
  threadslot:=deep;
end;

function expected(n: longint): longint; noinline;
begin
  expected:=deep;
end;

var
  slot1, slot2: pint64;
begin
  if threadslot(100,slot1)<>expected(100) then
    halt(1);
  { a program starts with zeros there }
  if slot1^<>0 then
    halt(2);
  slot1^:=$123456789abcdef0;
  if threadslot(-5,slot2)<>expected(-5) then
    halt(3);
  if (slot2<>slot1) or (slot2^<>$123456789abcdef0) then
    halt(4);
  writeln('ok');
end.
