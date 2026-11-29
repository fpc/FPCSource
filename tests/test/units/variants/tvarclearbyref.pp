{ %skiptarget=qnx,wdosx,palmos,macosclassic,embedded,zxspectrum,msxdos,amstradcpc,ps1 }
{ VarClear of a variant holding a reference to an array: the reference is cleared, and the array
  it refers to stays allocated, an array of variants with its elements cleared (as on win32 and
  win64). Elsewhere VariantClear passed the reference to SafeArrayDestroy as if it were the
  array; on x86_64-linux and aarch64-linux the variant kept the reference. }
program tvarclearbyref;

{$mode objfpc}{$H+}

uses
  SysUtils, Variants;

var
  gFailed: Integer = 0;

procedure Fail(const aWhat: string);
begin
  WriteLn('FAILED: ', aWhat);
  Inc(gFailed);
end;

procedure Check(aCondition: Boolean; const aWhat: string);
begin
  if not aCondition then
    Fail(aWhat);
end;

procedure ClearRef(aElemType: TVarType; const aName: string);
var
  lA, lR: Variant;
begin
  lA := VarArrayCreate([0, 2], aElemType);
  lA[1] := 42;
  TVarData(lR).VType := varArray or varByRef or aElemType;
  TVarData(lR).VPointer := @TVarData(lA).VArray;
  try
    VarClear(lR);
  except
    on E: Exception do
      Fail(aName + ': VarClear raised ' + E.ClassName);
  end;
  Check(TVarData(lR).VType = varEmpty, aName + ': the reference is not cleared, VType $' + IntToHex(TVarData(lR).VType, 4));
  if TVarData(lR).VType <> varEmpty then
    TVarData(lR).VType := varEmpty;
  Check(VarIsArray(lA), aName + ': the array is gone');
  if VarIsArray(lA) then
    begin
      Check(VarArrayHighBound(lA, 1) = 2, aName + ': the array''s bound changed');
      if aElemType = varVariant then
        { clearing a reference to an array of variants clears its elements }
        Check(VarIsEmpty(lA[1]), aName + ': element 1 is not cleared')
      else
        Check(lA[1] = 42, aName + ': element 1 changed');
    end;
  VarClear(lA);
  Check(TVarData(lA).VType = varEmpty, aName + ': the array cannot be cleared afterwards');
end;

begin
  ClearRef(varInteger, 'integer');
  ClearRef(varByte, 'byte');
  ClearRef(varVariant, 'variant');
  if gFailed <> 0 then
    Halt(1);
  WriteLn('ok');
end.
