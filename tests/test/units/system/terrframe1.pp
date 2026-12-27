{ The errors of a division and of a checked 64 bit multiplication are reported for
  code without a stack frame, also if the frame pointer register holds a value that
  is no frame (as C code may leave it) }
program terrframe1;

{$mode objfpc}

uses
  SysUtils;

var
  gZero: longint = 0;
  gValue: longint = 100;
  gBig: qword = qword(1) shl 40;

{$if defined(CPUARM) and not defined(CPUTHUMB) and not defined(CPUTHUMB2)}
procedure CallWithoutFrame(aProc: TProcedure); assembler; nostackframe;
asm
  stmfd sp!, {r11, lr}
  mvn r11, #15
  mov lr, pc
  mov pc, r0
  ldmfd sp!, {r11, pc}
end;
{$else}
procedure CallWithoutFrame(aProc: TProcedure);
begin
  aProc();
end;
{$endif}

{$push}
{$optimization stackframe}
{$q+}
procedure DivSigned;
begin
  gValue:=gValue div gZero;
end;

procedure DivUnsigned;
begin
  gValue:=dword(gValue) div dword(gZero);
end;

procedure MulOverflow;
begin
  gBig:=gBig*gBig;
end;
{$pop}

procedure Check(aProc: TProcedure; aClass: ExceptClass; aCode: longint);
begin
  try
    CallWithoutFrame(aProc);
  except
    on e: Exception do
      if e.ClassType=aClass then
        exit;
  end;
  writeln('wrong: ',aCode);
  halt(aCode);
end;

begin
  Check(@DivSigned,EDivByZero,1);
  Check(@DivUnsigned,EDivByZero,2);
  Check(@MulOverflow,EIntOverflow,3);
  writeln('ok');
end.
