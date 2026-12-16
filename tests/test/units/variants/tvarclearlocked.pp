{ %skiptarget=qnx,wdosx,palmos,macosclassic,embedded,zxspectrum,msxdos,amstradcpc,ps1 }
{ VarClear of a locked variant array, and an assignment to a variant holding one, raise
  EVariantArrayLockedError and keep the array, as Delphi does. VarClear returned normally,
  and an assignment overwrote the array. }
program tvarclearlocked;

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

procedure ClearLocked(aElemType: TVarType; const aName: string);
var
  lV: Variant;
  lRaised: Boolean;
begin
  lV := VarArrayCreate([0, 2], aElemType);
  lV[1] := 42;
  VarArrayLock(lV);
  lRaised := False;
  try
    VarClear(lV);
  except
    on E: EVariantArrayLockedError do
      lRaised := True;
    on E: Exception do
      Fail(aName + ': VarClear raised ' + E.ClassName);
  end;
  Check(lRaised, aName + ': VarClear of a locked array did not raise EVariantArrayLockedError');
  Check(VarIsArray(lV), aName + ': the locked array is gone');
  if VarIsArray(lV) then
    begin
      VarArrayUnlock(lV);
      if aElemType = varVariant then
        { the elements of an array of variants are cleared before the array is refused, as Delphi does }
        Check(VarIsEmpty(lV[1]), aName + ': element 1 is not cleared')
      else
        Check(lV[1] = 42, aName + ': element 1 changed');
      try
        VarClear(lV);
      except
        on E: Exception do
          Fail(aName + ': VarClear after unlocking raised ' + E.ClassName);
      end;
    end;
  Check(TVarData(lV).VType = varEmpty, aName + ': not empty after unlocking and clearing');
end;

{ an assignment clears the destination first: a locked array refuses it and stays }
procedure AssignToLocked;
var
  lV: Variant;
  lRaised: Boolean;
begin
  lV := VarArrayCreate([0, 2], varInteger);
  VarArrayLock(lV);
  lRaised := False;
  try
    lV := 5;
  except
    on E: EVariantArrayLockedError do
      lRaised := True;
    on E: Exception do
      Fail('assign: raised ' + E.ClassName);
  end;
  Check(lRaised, 'assign: assigning to a locked array did not raise EVariantArrayLockedError');
  Check(VarIsArray(lV), 'assign: the locked array was overwritten');
  if VarIsArray(lV) then
    begin
      Check(VarArrayHighBound(lV, 1) = 2, 'assign: the array''s bound changed');
      VarArrayUnlock(lV);
      VarClear(lV);
    end;
  Check(TVarData(lV).VType = varEmpty, 'assign: not empty after unlocking and clearing');
end;

{ copying an array of variants into an OleVariant makes the new array before clearing the
  destination: when the destination is a locked array, the new array is freed again }
procedure CopyToLocked;
var
  lSource: Variant;
  lDest: OleVariant;
  lManager: TVariantManager;
  lOriginal: PVarArray;
  lRaised: Boolean;
{$ifdef unix}
  lBefore, lAfter: PtrUInt;
{$endif}
begin
  lSource := VarArrayCreate([0, 2], varVariant);
  lSource[1] := 42;
  lDest := VarArrayCreate([0, 2], varInteger);
  VarArrayLock(lDest);
  lOriginal := TVarData(lDest).VArray;
  lRaised := False;
  { called directly: "lDest := lSource" would copy into a temporary first, which is still
    alive when the heap is measured below }
  GetVariantManager(lManager);
{$ifdef unix}
  lBefore := GetFPCHeapStatus.CurrHeapUsed;
{$endif}
  try
    lManager.olevarfromvar(lDest, lSource);
  except
    on E: EVariantArrayLockedError do
      lRaised := True;
    on E: Exception do
      Fail('copy: raised ' + E.ClassName);
  end;
{$ifdef unix}
  { here the arrays are allocated on this heap, which reports what is in use }
  lAfter := GetFPCHeapStatus.CurrHeapUsed;
  Check(lAfter = lBefore, 'copy: ' + IntToStr(PtrInt(lAfter - lBefore)) + ' bytes more in use after the refused copy');
{$endif}
  Check(lRaised, 'copy: copying into a locked array did not raise EVariantArrayLockedError');
  Check(VarIsArray(lDest) and (TVarData(lDest).VArray = lOriginal), 'copy: the locked array was replaced');
  if VarIsArray(lDest) and (TVarData(lDest).VArray = lOriginal) then
    VarArrayUnlock(lDest);
  VarClear(lDest);
end;

begin
  ClearLocked(varInteger, 'integer');
  ClearLocked(varVariant, 'variant');
  AssignToLocked;
  CopyToLocked;
  if gFailed <> 0 then
    Halt(1);
  WriteLn('ok');
end.
