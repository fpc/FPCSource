{ %skiptarget=qnx,wdosx,palmos,macosclassic,embedded,zxspectrum,msxdos,amstradcpc,ps1 }
{ Copying a variant that holds a reference to an array copies the reference (as on win32 and win64),
  also for an element of an array of variants. Elsewhere VariantCopy read the reference as the array.
  Copying one that holds a reference to a value of an unknown type raises EVariantBadVarTypeError, as
  copying such a value does; an operator copies its left operand. }
program tvarcopybyref;

{$mode objfpc}{$H+}

uses
  SysUtils, Variants, VarUtils;

var
  gFailed: Integer = 0;

procedure Check(aOk: Boolean; const aWhat: string);
begin
  if not aOk then
    begin
      WriteLn('FAILED: ', aWhat);
      Inc(gFailed);
    end;
end;

{ the references made here are dropped without a clear, so that this test does not depend on how a
  reference to an array is cleared }
procedure MakeRef(var aRef: Variant; var aArray: Variant);
begin
  TVarData(aRef).VType := varArray or varByRef or varInteger;
  TVarData(aRef).VPointer := @TVarData(aArray).VArray;
end;

procedure Forget(var aV: Variant);
begin
  TVarData(aV).VType := varEmpty;
end;

procedure CopyRef;
var
  lA, lR, lC: Variant;
begin
  lA := VarArrayCreate([0, 2], varInteger);
  lA[1] := 42;
  MakeRef(lR, lA);
  try
    lC := lR;
    Check(TVarData(lC).VType = varArray or varByRef or varInteger, 'copy: VType $' + IntToHex(TVarData(lC).VType, 4));
    Check(TVarData(lC).VPointer = @TVarData(lA).VArray, 'copy: not the same reference');
  except
    on E: Exception do
      Check(False, 'copy: raised ' + E.ClassName);
  end;
  Check(VarArrayHighBound(lA, 1) = 2, 'copy: the array''s bound changed');
  Check(lA[1] = 42, 'copy: element 1 changed');
  Forget(lC);
  Forget(lR);
end;

procedure CopyElement;
var
  lA, lR, lHold, lCopy: Variant;
  lP: PVarData;
begin
  lA := VarArrayCreate([0, 2], varInteger);
  lA[1] := 42;
  MakeRef(lR, lA);
  lHold := VarArrayCreate([0, 0], varVariant);
  try
    lHold[0] := lR;
    lCopy := lHold;
    lP := VarArrayLock(lCopy);
    try
      Check(lP^.VType = varArray or varByRef or varInteger, 'element: VType $' + IntToHex(lP^.VType, 4));
      Check(lP^.VPointer = @TVarData(lA).VArray, 'element: not the same reference');
    finally
      VarArrayUnlock(lCopy);
    end;
  except
    on E: Exception do
      Check(False, 'element: raised ' + E.ClassName);
  end;
  Check(lA[1] = 42, 'element: element 1 changed');
  if VarIsArray(lCopy) then
    begin
      Forget(PVariant(VarArrayLock(lCopy))^);
      VarArrayUnlock(lCopy);
    end;
  Forget(PVariant(VarArrayLock(lHold))^);
  VarArrayUnlock(lHold);
  Forget(lR);
end;

{ a reference to a value of type aCode: VariantCopy itself, an assignment, and a sum with it on the left }
procedure CopyCode(aCode: TVarType; aKnown: Boolean);
var
  lBuf: array[0..15] of Byte;
  lR, lC: Variant;
  lD: TVarData;
  lWhat, lRaised: string;
begin
  lWhat := '$' + IntToHex(aCode, 4) + ' by reference: ';
  FillChar(lBuf, SizeOf(lBuf), 0);
  TVarData(lR).VType := aCode or varByRef;
  TVarData(lR).VPointer := @lBuf;
  VariantInit(lD);
  lD.VType := varInteger;
  lD.VInteger := 7;
  if aKnown then
    begin
      Check(VariantCopy(lD, TVarData(lR)) = VAR_OK, lWhat + 'VariantCopy refused it');
      Check((lD.VType = aCode or varByRef) and (lD.VPointer = @lBuf), lWhat + 'VariantCopy made another reference');
    end
  else
    begin
      Check(VariantCopy(lD, TVarData(lR)) = VAR_BADVARTYPE, lWhat + 'VariantCopy did not refuse it');
      Check((lD.VType = varInteger) and (lD.VInteger = 7), lWhat + 'VariantCopy changed its destination');
    end;
  lRaised := '';
  try
    lC := lR;
  except
    on E: Exception do
      lRaised := E.ClassName;
  end;
  if aKnown then
    begin
      Check(lRaised = '', lWhat + 'the copy raised ' + lRaised);
      Check(TVarData(lC).VType = aCode or varByRef, lWhat + 'the copy has type $' + IntToHex(TVarData(lC).VType, 4));
      Check(TVarData(lC).VPointer = @lBuf, lWhat + 'the copy is not the same reference');
    end
  else
    begin
      Check(lRaised = 'EVariantBadVarTypeError', lWhat + 'the copy raised [' + lRaised + ']');
      lRaised := '';
      try
        lC := lR + 3;
      except
        on E: Exception do
          lRaised := E.ClassName;
      end;
      Check(lRaised = 'EVariantBadVarTypeError', lWhat + 'the sum raised [' + lRaised + ']');
    end;
  Forget(lC);
  Forget(lR);
end;

begin
  CopyRef;
  CopyElement;
  CopyCode(varSmallInt, True);
  CopyCode(varInteger, True);
  CopyCode(varOleStr, True);
  CopyCode(varVariant, True);
  CopyCode(varDecimal, True);
  CopyCode(varShortInt, True);
  CopyCode(varQWord, True);
  CopyCode($17, True);
{$ifndef windows}
  { FPC's own types; Windows does not know them }
  CopyCode(varAny, True);
  CopyCode(varUString, True);
{$endif}
  CopyCode($0F, False);
  CopyCode($18, False);
  CopyCode($200, False);
  { a flag no reference has beside a known type }
  CopyCode($1000 or varInteger, False);
  CopyCode($8000 or varInteger, False);
  if gFailed <> 0 then
    Halt(1);
  WriteLn('ok');
end.
