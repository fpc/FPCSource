{ %skiptarget=qnx,wdosx,palmos,macosclassic,embedded,zxspectrum,msxdos,amstradcpc,ps1 }
{ Copying a variant that holds a reference to an array copies the reference (as on win32 and win64),
  also for an element of an array of variants. Elsewhere VariantCopy read the reference as the array. }
program tvarcopybyref;

{$mode objfpc}{$H+}

uses
  SysUtils, Variants;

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

begin
  CopyRef;
  CopyElement;
  if gFailed <> 0 then
    Halt(1);
  WriteLn('ok');
end.
