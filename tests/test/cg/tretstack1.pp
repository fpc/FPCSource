{ %cpu=i386 }

{ The stack pointer is the same before and after a call of a routine of the
  system unit that removes its own parameters from the stack. On targets with
  a stack that is aligned to 16 bytes, the caller has to move it back. }

{$mode objfpc}

type
  TSet = set of byte;

var
  Q, QResult: qword;
  I, IResult: int64;
  D: double;
  S1, S2, SResult: TSet;

function StackPointer: ptruint; assembler; nostackframe;
asm
  movl %esp,%eax
end;

procedure Check(Nr: longint; Before, After: ptruint; Right: boolean);
begin
  if Before<>After then
    begin
      writeln(Nr,': the stack pointer has moved by ',longint(After-Before));
      halt(Nr);
    end;
  if not Right then
    begin
      writeln(Nr,': wrong result');
      halt(Nr+20);
    end;
end;

{$ifdef unix}
{ on Unix, a safecall routine has the calling convention of a C function }
procedure SafeRoutine(A, B: longint); safecall; public name 'TRETSTACK1_SAFEROUTINE';
begin
  if (A<>1) or (B<>2) then
    halt(40);
end;

function SafeRoutineAsC(A, B: longint): longint; cdecl; external name 'TRETSTACK1_SAFEROUTINE';
{$endif}

procedure Test;
var
{$ifdef unix}
  Status: longint;
{$endif}
  Before, After: ptruint;
begin
  Before:=StackPointer;
  QResult:=qword(1234567890123456789) div Q;
  After:=StackPointer;
  Check(1,Before,After,QResult=1234567890123456789 div 1000003);

  Before:=StackPointer;
  IResult:=int64(-1234567890123456789) mod I;
  After:=StackPointer;
  Check(2,Before,After,IResult=-1234567890123456789 mod 1000003);

  Before:=StackPointer;
  IResult:=SarInt64(I,3);
  After:=StackPointer;
  Check(3,Before,After,IResult=1000003 div 8);

  Before:=StackPointer;
  SResult:=S1+S2;
  After:=StackPointer;
  Check(4,Before,After,SResult=[1,2,200]);

  Before:=StackPointer;
  D:=frac(D);
  After:=StackPointer;
  Check(5,Before,After,D=0.75);

{$ifdef unix}
  Before:=StackPointer;
  Status:=SafeRoutineAsC(1,2);
  After:=StackPointer;
  Check(6,Before,After,Status=0);
{$endif}
end;

begin
  Q:=1000003;
  I:=1000003;
  D:=2.75;
  S1:=[1,200];
  S2:=[2,200];
  Test;
  writeln('ok');
end.
