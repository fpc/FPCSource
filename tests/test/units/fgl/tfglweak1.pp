{ The fgl lists and maps move their items in memory, which a reference with
  System.WeakAttribute, known by its address, does not survive: creating one
  whose item, key or data type holds such a reference raises EListError. An
  item type that holds an ordinary interface reference is accepted. }
program tfglweak1;

{$mode objfpc}{$H+}
{$modeswitch prefixedattributes}
{$modeswitch advancedrecords}

uses
  SysUtils, fgl;

type
  TWeakRec = record
  public
    [Weak] Faint: IInterface;
    Tag: LongInt;
    class operator = (const aLeft, aRight: TWeakRec): Boolean;
    class operator < (const aLeft, aRight: TWeakRec): Boolean;
    class operator > (const aLeft, aRight: TWeakRec): Boolean;
  end;

  TStrongRec = record
  public
    Strong: IInterface;
    Tag: LongInt;
    class operator = (const aLeft, aRight: TStrongRec): Boolean;
  end;

  { pointer sized, with the methods TFPGInterfacedObjectList and
    TFPGMapInterfacedObjectData call on an item; their type parameters are
    not constrained to interfaces }
  TWeakIntfRec = record
  public
    [Weak] Faint: IInterface;
    function _AddRef: LongInt;
    function _Release: LongInt;
    class operator Explicit(const aRec: TWeakIntfRec): Pointer;
  end;

  TWeakRecList = specialize TFPGList<TWeakRec>;
  TStrongRecList = specialize TFPGList<TStrongRec>;
  TIntWeakRecMap = specialize TFPGMap<LongInt, TWeakRec>;
  TWeakRecObjectMap = specialize TFPGMapObject<TWeakRec, TObject>;
  TWeakRecIntfMap = specialize TFPGMapInterfacedObjectData<TWeakRec, IInterface>;
  TWeakIntfRecList = specialize TFPGInterfacedObjectList<TWeakIntfRec>;
  TIntWeakIntfRecMap = specialize TFPGMapInterfacedObjectData<LongInt, TWeakIntfRec>;

function TWeakIntfRec._AddRef: LongInt;
begin
  Result := 1;
end;

function TWeakIntfRec._Release: LongInt;
begin
  Result := 1;
end;

class operator TWeakIntfRec.Explicit(const aRec: TWeakIntfRec): Pointer;
begin
  Result := Pointer(aRec.Faint);
end;

class operator TWeakRec.= (const aLeft, aRight: TWeakRec): Boolean;
begin
  Result := aLeft.Tag = aRight.Tag;
end;

class operator TWeakRec.< (const aLeft, aRight: TWeakRec): Boolean;
begin
  Result := aLeft.Tag < aRight.Tag;
end;

class operator TWeakRec.> (const aLeft, aRight: TWeakRec): Boolean;
begin
  Result := aLeft.Tag > aRight.Tag;
end;

class operator TStrongRec.= (const aLeft, aRight: TStrongRec): Boolean;
begin
  Result := aLeft.Tag = aRight.Tag;
end;

var
  gErrors: LongInt = 0;

procedure Refused(aRow: LongInt; aList: TObject; aRaised: Boolean);
begin
  if not aRaised then
  begin
    Writeln('row ', aRow, ': created, expected EListError');
    Inc(gErrors);
  end;
  aList.Free;
end;

var
  lList: TObject;
  lRaised: Boolean;
  lStrong: TStrongRecList;
  lRec: TStrongRec;
begin
  lList := nil;
  lRaised := False;
  try
    lList := TWeakRecList.Create;
  except
    on EListError do
      lRaised := True;
  end;
  Refused(1, lList, lRaised);

  lList := nil;
  lRaised := False;
  try
    lList := TIntWeakRecMap.Create;
  except
    on EListError do
      lRaised := True;
  end;
  Refused(2, lList, lRaised);

  lList := nil;
  lRaised := False;
  try
    lList := TWeakRecObjectMap.Create;
  except
    on EListError do
      lRaised := True;
  end;
  Refused(3, lList, lRaised);

  lList := nil;
  lRaised := False;
  try
    lList := TWeakRecIntfMap.Create;
  except
    on EListError do
      lRaised := True;
  end;
  Refused(4, lList, lRaised);

  lList := nil;
  lRaised := False;
  try
    lList := TWeakIntfRecList.Create;
  except
    on EListError do
      lRaised := True;
  end;
  Refused(6, lList, lRaised);

  lList := nil;
  lRaised := False;
  try
    lList := TIntWeakIntfRecMap.Create;
  except
    on EListError do
      lRaised := True;
  end;
  Refused(7, lList, lRaised);

  lStrong := TStrongRecList.Create;
  lRec.Strong := TInterfacedObject.Create;
  lRec.Tag := 5;
  lStrong.Add(lRec);
  if (lStrong.Count <> 1) or (lStrong[0].Tag <> 5) or (lStrong[0].Strong <> lRec.Strong) then
  begin
    Writeln('row 5: an item with an ordinary interface reference was not kept');
    Inc(gErrors);
  end;
  lStrong.Free;

  if gErrors <> 0 then
    Halt(1);
  Writeln('ok');
end.
