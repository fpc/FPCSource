{
    This file is part of the Free Pascal run time library.
    Copyright (c) 1999-2024 by Florian Klaempfl
    member of the Free Pascal development team

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

**********************************************************************}

{$asmmode att}
function GetRoundMode: TFPURoundingMode;
begin
  Result := TFPURoundingMode((Get8087CW shr 10) and 3);
end;


function SetRoundMode(const RoundMode: TFPURoundingMode): TFPURoundingMode;
var
  CtlWord: Word;
begin
  softfloat_rounding_mode:=RoundMode;
  CtlWord := Get8087CW;
  Set8087CW((CtlWord and $F3FF) or (Ord(RoundMode) shl 10));
  if has_sse_support then
    SetMXCSR((GetMXCSR and $ffff9fff) or (dword(RoundMode) shl 13));
  Result := TFPURoundingMode((CtlWord shr 10) and 3);
end;

function GetPrecisionMode: TFPUPrecisionMode;
begin
  Result := TFPUPrecisionMode((Get8087CW shr 8) and 3);
end;

function SetPrecisionMode(const Precision: TFPUPrecisionMode): TFPUPrecisionMode;
var
  CtlWord: Word;
begin
  CtlWord := Get8087CW;
  Set8087CW((CtlWord and $FCFF) or (Ord(Precision) shl 8));
  Result := TFPUPrecisionMode((CtlWord shr 8) and 3);
end;

function GetExceptionMask: TFPUExceptionMask;
begin
  Result := TFPUExceptionMask(Longint(Get8087CW and $3F));
end;

function SetExceptionMask(const Mask: TFPUExceptionMask): TFPUExceptionMask;
var
  CtlWord: Word;
begin
  softfloat_exception_mask:=Mask;
  CtlWord := Get8087CW;
  Set8087CW( (CtlWord and $FFC0) or Byte(Longint(Mask)) );
  if has_sse_support then
    SetMXCSR((GetMXCSR and $ffffe07f) or (dword(Mask) shl 7));
  Result := TFPUExceptionMask(Longint(CtlWord and $3F));
end;

{$define FPC_MATH_HAS_EXCEPTION_FLAGS}

{ x87 status word }
function Get8087SW: word; assembler; nostackframe;
asm
  fnstsw %ax
end;


{ Set the exception flags of the x87 status word to the low 6 bits of aFlags,
  without making them pending: the error summary and busy bits are cleared. }
procedure Set8087Flags(aFlags: dword);
var
  lEnv: array[0..6] of dword;
begin
  asm
    fnstenv lEnv
  end;
  lEnv[1]:=(lEnv[1] and not dword($80BF)) or (aFlags and $3F);
  asm
    fldenv lEnv
  end;
end;


procedure ClearAllExceptions(RaisePending: Boolean);
begin
  if RaisePending then
    asm
      fwait
    end;
  asm
    fnclex
  end;
  if has_sse_support then
    SetMXCSR(GetMXCSR and not dword($3F));
end;


function GetExceptions: TArithmeticExceptions;
var
  lFlags: dword;
begin
  lFlags:=Get8087SW;
  if has_sse_support then
    lFlags:=lFlags or GetMXCSR;
  Result:=TArithmeticExceptions(lFlags and $3F);
end;


function SetExceptions(const Exceptions: TArithmeticExceptions): TArithmeticExceptions;
begin
  Result:=GetExceptions;
  Set8087Flags(dword(Exceptions));
  if has_sse_support then
    SetMXCSR((GetMXCSR and not dword($3F)) or (dword(Exceptions) and $3F));
end;
