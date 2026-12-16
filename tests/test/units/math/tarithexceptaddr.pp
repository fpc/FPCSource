{ the error address of an unmasked exception raised by ClearExceptions/RaiseExceptions
  must be the call site, both for the math and the basemath routines }
program tarithexceptaddr;

{$mode objfpc}{$h+}

uses
  SysUtils, BaseMath, Math;


procedure MathClear;
begin
  SetExceptions([exZeroDivide]);
  Math.ClearExceptions(True,[exZeroDivide]);
end;


procedure MathRaise;
begin
  SetExceptions([exZeroDivide]);
  Math.RaiseExceptions([exZeroDivide]);
end;


procedure BaseMathClear;
begin
  SetExceptions([exZeroDivide]);
  BaseMath.ClearExceptions(True,[exZeroDivide]);
end;


procedure BaseMathRaise;
begin
  SetExceptions([exZeroDivide]);
  BaseMath.RaiseExceptions([exZeroDivide]);
end;


{ halts with aCode if aProc does not raise EZeroDivide at an address inside aProc }
procedure Check(aCode: Integer; aProc: TProcedure; const aName: string);
var
  lAddr: CodePointer;
begin
  lAddr:=nil;
  try
    aProc();
  except
    on EZeroDivide do
      lAddr:=ExceptAddr;
  end;
  if lAddr=nil then
    begin
    writeln('Failed: ',aName,' did not raise EZeroDivide');
    halt(aCode);
    end;
  { the error address is the return address of the call in aProc, which is a small procedure }
  if (PtrUInt(lAddr)<=PtrUInt(CodePointer(aProc))) or (PtrUInt(lAddr)-PtrUInt(CodePointer(aProc))>512) then
    begin
    writeln('Failed: ',aName,' reported error address $',HexStr(lAddr),', calling procedure starts at $',HexStr(CodePointer(aProc)));
    halt(aCode+1);
    end;
end;


var
  lOldMask: TArithmeticExceptionMask;

begin
  lOldMask:=SetExceptionMask(exAllArithmeticExceptions-[exZeroDivide]);
  Check(10,@MathClear,'Math.ClearExceptions');
  Check(20,@MathRaise,'Math.RaiseExceptions');
  Check(30,@BaseMathClear,'BaseMath.ClearExceptions');
  Check(40,@BaseMathRaise,'BaseMath.RaiseExceptions');
  SetExceptionMask(lOldMask);
  ClearExceptions(False);
  writeln('ok');
end.
