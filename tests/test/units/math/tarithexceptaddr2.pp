{ basemath does not use sysutils: the runtime error raised by RaiseExceptions for an
  unmasked exception must be reported at the call site }
program tarithexceptaddr2;

uses
  BaseMath;


procedure RaiseZeroDivide;
begin
  SetExceptions([exZeroDivide]);
  RaiseExceptions([exZeroDivide]);
end;


procedure CheckErrorAddr;
begin
  { the error address is the return address of the call in RaiseZeroDivide, which is a small procedure }
  if (ExitCode=208) and (PtrUInt(ErrorAddr)>PtrUInt(@RaiseZeroDivide)) and
     (PtrUInt(ErrorAddr)-PtrUInt(@RaiseZeroDivide)<=512) then
    begin
    writeln('ok');
    ExitCode:=0;
    end
  else
    begin
    writeln('Failed: exit code ',ExitCode,', error address $',HexStr(ErrorAddr),
      ', calling procedure starts at $',HexStr(@RaiseZeroDivide));
    ExitCode:=1;
    end;
  { suppress the runtime error message }
  ErrorAddr:=nil;
end;


begin
  AddExitProc(@CheckErrorAddr);
  SetExceptionMask(exAllArithmeticExceptions-[exZeroDivide]);
  RaiseZeroDivide;
  writeln('Failed: no runtime error');
  halt(1);
end.
