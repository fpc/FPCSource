{
    This file is part of the Free Pascal run time library.
    Copyright (c) 1999-2005 by Florian Klaempfl
    member of the Free Pascal development team

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{-------------------------------------------------------------------------
 Using functions from AMath/DAMath libraries, which are covered by the
 following license:

 (C) Copyright 2009-2013 Wolfgang Ehrhardt

 This software is provided 'as-is', without any express or implied warranty.
 In no event will the authors be held liable for any damages arising from
 the use of this software.

 Permission is granted to anyone to use this software for any purpose,
 including commercial applications, and to alter it and redistribute it
 freely, subject to the following restrictions:

 1. The origin of this software must not be misrepresented; you must not
    claim that you wrote the original software. If you use this software in
    a product, an acknowledgment in the product documentation would be
    appreciated but is not required.

 2. Altered source versions must be plainly marked as such, and must not be
    misrepresented as being the original software.

 3. This notice may not be removed or altered from any source distribution.
----------------------------------------------------------------------------}

{$MODE objfpc}
{$inline on }
{$GOTO on}
{$IFNDEF FPC_DOTTEDUNITS}
unit BaseMath;
{$ENDIF FPC_DOTTEDUNITS}
interface

{$ifndef FPUNONE}

{ cpu specific stuff }

type
  TFPURoundingMode = system.TFPURoundingMode;
  TFPUPrecisionMode = system.TFPUPrecisionMode;
  TFPUException = system.TFPUException;
  TFPUExceptionMask = system.TFPUExceptionMask;
  { Floating-point exception, Delphi name of TFPUException. }
  TArithmeticException = TFPUException;
  { Set of floating-point exception flags. }
  TArithmeticExceptions = TFPUExceptionMask;
  { Set of masked floating-point exceptions. }
  TArithmeticExceptionMask = TFPUExceptionMask;

const
  exAllArithmeticExceptions = [exInvalidOp, exDenormalized, exZeroDivide, exOverflow, exUnderflow, exPrecision];
  { Default flags of ClearExceptions and RaiseExceptions: all pending exceptions. }
  DefaultExceptionFlags = [];
  { Value of DefaultExceptionFlags in Delphi versions before 12. }
  LegacyExceptionFlags = [exInvalidOp, exZeroDivide, exOverflow];

function GetRoundMode: TFPURoundingMode;
function SetRoundMode(const RoundMode: TFPURoundingMode): TFPURoundingMode;
function GetPrecisionMode: TFPUPrecisionMode;
function SetPrecisionMode(const Precision: TFPUPrecisionMode): TFPUPrecisionMode;
function GetExceptionMask: TFPUExceptionMask;
function SetExceptionMask(const Mask: TFPUExceptionMask): TFPUExceptionMask;
{ Clear pending floating-point exception flags. With ExceptionFlags=[] all flags are cleared,
  otherwise only the given ones. RaisePending first raises the pending exceptions that are
  not masked. }
procedure ClearExceptions(RaisePending: Boolean = true; ExceptionFlags: TArithmeticExceptions = DefaultExceptionFlags);
{ Return the cumulative floating-point exception flags. }
function GetExceptions: TArithmeticExceptions;
{ Set the cumulative floating-point exception flags and return the previous ones. }
function SetExceptions(const Exceptions: TArithmeticExceptions): TArithmeticExceptions;
{ Raise the pending unmasked exceptions among ExceptionFlags (all when []) and clear those flags. }
procedure RaiseExceptions(const ExceptionFlags: TArithmeticExceptions = DefaultExceptionFlags);
{ ClearExceptions which reports the runtime error of an unmasked exception at ErrorAddr/ErrorFrame;
  used by the math unit to report the error at the caller of its routines }
procedure ClearExceptionsAddrFrame(RaisePending: Boolean; ExceptionFlags: TArithmeticExceptions; ErrorAddr: CodePointer; ErrorFrame: Pointer);

{$endif FPUNONE}

implementation

{$ifndef FPUNONE}

{ include CPU specific stuff }

{$I basemath.inc}

{$ifndef FPC_MATH_HAS_EXCEPTION_FLAGS}
function GetExceptions: TArithmeticExceptions;
begin
  Result:=softfloat_exception_flags;
end;


function SetExceptions(const Exceptions: TArithmeticExceptions): TArithmeticExceptions;
begin
  Result:=softfloat_exception_flags;
  softfloat_exception_flags:=Exceptions;
end;
{$endif FPC_MATH_HAS_EXCEPTION_FLAGS}


{ system unit: calls ErrorProc, then halts with a runtime error at addr/frame }
procedure HandleErrorAddrFrame(Errno: TExitCode; addr: CodePointer; frame: Pointer); {$ifdef CPUI386} register; {$endif} external name 'FPC_BREAK_ERROR';


{ Runtime error at aAddr/aFrame, passed to ErrorProc first, for an exception of aFlags
  that is not masked; the error codes are those of float_raise. }
procedure RaiseUnmaskedExceptions(aFlags: TArithmeticExceptions; aAddr: CodePointer; aFrame: Pointer);
var
  lCode: Longint;
begin
  aFlags:=aFlags-GetExceptionMask;
  if exInvalidOp in aFlags then
    lCode:=207
  else if exZeroDivide in aFlags then
    lCode:=208
  else if exOverflow in aFlags then
    lCode:=205
  else if exUnderflow in aFlags then
    lCode:=206
  else if exPrecision in aFlags then
    lCode:=207
  else if exDenormalized in aFlags then
    lCode:=216
  else
    exit;
  HandleErrorAddrFrame(lCode,aAddr,aFrame);
end;


procedure ClearExceptionsAddrFrame(RaisePending: Boolean; ExceptionFlags: TArithmeticExceptions; ErrorAddr: CodePointer; ErrorFrame: Pointer);
var
  lPending: TArithmeticExceptions;
begin
  if ExceptionFlags=[] then
    ClearAllExceptions(RaisePending)
  else
    begin
    lPending:=GetExceptions*ExceptionFlags;
    SetExceptions(GetExceptions-ExceptionFlags);
    if RaisePending then
      RaiseUnmaskedExceptions(lPending,ErrorAddr,ErrorFrame);
    end;
end;


procedure ClearExceptions(RaisePending: Boolean; ExceptionFlags: TArithmeticExceptions);
begin
  ClearExceptionsAddrFrame(RaisePending,ExceptionFlags,get_caller_addr(get_frame),get_caller_frame(get_frame));
end;


procedure RaiseExceptions(const ExceptionFlags: TArithmeticExceptions);
begin
  ClearExceptionsAddrFrame(True,ExceptionFlags,get_caller_addr(get_frame),get_caller_frame(get_frame));
end;

{$endif FPUNONE}

end.
