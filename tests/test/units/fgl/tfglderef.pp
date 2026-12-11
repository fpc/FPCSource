{ Tests TFPSList/TFPG* Deref(FromIndex, ToIndex) and SetCount behavior }
program tfglderef;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

uses
  SysUtils, fgl;

type
  TTrackedObj = class
  public
    class var LiveCount: Integer;
    constructor Create;
    destructor Destroy; override;
  end;

  TTrackedIntfObj = class(TInterfacedObject)
  public
    class var LiveCount: Integer;
    constructor Create;
    destructor Destroy; override;
  end;

  TManagedKey = record
    Tag: Integer;
    Intf: IInterface;
    class operator =(const aLeft, aRight: TManagedKey): Boolean;
    class operator <(const aLeft, aRight: TManagedKey): Boolean;
    class operator >(const aLeft, aRight: TManagedKey): Boolean;
  end;

  TByteList = specialize TFPGList<Byte>;
  TIntfList = specialize TFPGList<IInterface>;
  TObjList = specialize TFPGObjectList<TTrackedObj>;
  TIntfObjList = specialize TFPGInterfacedObjectList<IInterface>;
  TIntIntMap = specialize TFPGMap<Integer, Integer>;
  TIntIntfMap = specialize TFPGMap<Integer, IInterface>;
  TIntfIntMap = specialize TFPGMap<TManagedKey, Integer>;
  TIntObjMap = specialize TFPGMapObject<Integer, TTrackedObj>;
  TIntfObjMap = specialize TFPGMapObject<TManagedKey, TTrackedObj>;

  TCustomFPSList = class(TFPSList)
  public
    DerefCount: Integer;
  protected
    procedure Deref(Item: Pointer); override;
  end;

  TCustomByteList = class(TByteList)
  public
    DerefCount: Integer;
  protected
    procedure Deref(Item: Pointer); override;
  end;

  TCustomObjList = class(TObjList)
  public
    DerefCount: Integer;
  protected
    procedure Deref(Item: Pointer); override;
  end;

constructor TTrackedObj.Create;
begin
  inherited Create;
  Inc(LiveCount);
end;

destructor TTrackedObj.Destroy;
begin
  Dec(LiveCount);
  inherited Destroy;
end;

constructor TTrackedIntfObj.Create;
begin
  inherited Create;
  Inc(LiveCount);
end;

destructor TTrackedIntfObj.Destroy;
begin
  Dec(LiveCount);
  inherited Destroy;
end;

class operator TManagedKey.=(const aLeft, aRight: TManagedKey): Boolean;
begin
  Result := aLeft.Tag = aRight.Tag;
end;

class operator TManagedKey.<(const aLeft, aRight: TManagedKey): Boolean;
begin
  Result := aLeft.Tag < aRight.Tag;
end;

class operator TManagedKey.>(const aLeft, aRight: TManagedKey): Boolean;
begin
  Result := aLeft.Tag > aRight.Tag;
end;

procedure TCustomFPSList.Deref(Item: Pointer);
begin
  Inc(DerefCount);
  inherited Deref(Item);
end;

procedure TCustomByteList.Deref(Item: Pointer);
begin
  Inc(DerefCount);
  inherited Deref(Item);
end;

procedure TCustomObjList.Deref(Item: Pointer);
begin
  Inc(DerefCount);
  inherited Deref(Item);
end;

procedure Check(aCode: Integer; aCond: Boolean; const aMsg: string);
begin
  if not aCond then
  begin
    Writeln('FAIL #', aCode, ': ', aMsg);
    Halt(aCode);
  end;
end;

procedure TestSetCountZeroing;
var
  lList: TByteList;
  i: Integer;
begin
  lList := TByteList.Create;
  try
    { Grow directly via SetCount (exercises OldCapacity = 0 path) }
    lList.Count := 16;
    for i := 0 to 15 do
      Check(1, lList[i] = 0, 'initial SetCount zeroed');
    for i := 0 to 15 do
      lList[i] := Byte(i + 1);
    { Shrink then regrow within existing capacity and beyond }
    lList.Count := 4;
    lList.Count := 24;
    for i := 0 to 3 do
      Check(2, lList[i] = Byte(i + 1), 'preserved prefix');
    for i := 4 to 23 do
      Check(3, lList[i] = 0, 'regrown slots zeroed');
    lList.DeleteRange(2, 10);
    Check(4, lList.Count = 15, 'DeleteRange count');
    lList.Clear;
    Check(5, lList.Count = 0, 'Clear count');
  finally
    lList.Free;
  end;
end;

procedure TestManagedList;
var
  lList: TIntfList;
  i: Integer;
begin
  TTrackedIntfObj.LiveCount := 0;
  lList := TIntfList.Create;
  try
    for i := 1 to 10 do
      lList.Add(TTrackedIntfObj.Create);
    Check(10, TTrackedIntfObj.LiveCount = 10, '10 interfaces live');
    lList.Count := 7;
    Check(11, TTrackedIntfObj.LiveCount = 7, 'SetCount finalized 3 interfaces');
    lList.DeleteRange(1, 3);
    Check(12, TTrackedIntfObj.LiveCount = 4, 'DeleteRange finalized 3 interfaces');
    lList.Clear;
    Check(13, TTrackedIntfObj.LiveCount = 0, 'Clear finalized remaining interfaces');
    for i := 1 to 5 do
      lList.Add(TTrackedIntfObj.Create);
  finally
    lList.Free;
  end;
  Check(14, TTrackedIntfObj.LiveCount = 0, 'Free finalized interfaces');
end;

procedure TestObjectList;
var
  lList: TObjList;
  lObjs: array[0..5] of TTrackedObj;
  i: Integer;
begin
  { Owning list }
  TTrackedObj.LiveCount := 0;
  lList := TObjList.Create(True);
  try
    for i := 1 to 10 do
      lList.Add(TTrackedObj.Create);
    Check(20, TTrackedObj.LiveCount = 10, '10 objects live');
    lList.Count := 7;
    Check(21, TTrackedObj.LiveCount = 7, 'SetCount freed 3 objects');
    lList.DeleteRange(1, 3);
    Check(22, TTrackedObj.LiveCount = 4, 'DeleteRange freed 3 objects');
    lList.Clear;
    Check(23, TTrackedObj.LiveCount = 0, 'Clear freed remaining objects');
    for i := 1 to 4 do
      lList.Add(TTrackedObj.Create);
  finally
    lList.Free;
  end;
  Check(24, TTrackedObj.LiveCount = 0, 'Free freed objects');

  { Non-owning list }
  TTrackedObj.LiveCount := 0;
  lList := TObjList.Create(False);
  try
    for i := 0 to 5 do
    begin
      lObjs[i] := TTrackedObj.Create;
      lList.Add(lObjs[i]);
    end;
    lList.Count := 4;
    lList.DeleteRange(1, 2);
    lList.Clear;
    Check(25, TTrackedObj.LiveCount = 6, 'non-owning list did not free objects');
  finally
    lList.Free;
    for i := 0 to 5 do
      lObjs[i].Free;
  end;
  Check(26, TTrackedObj.LiveCount = 0, 'manual free cleaned objects');
end;

procedure TestInterfacedObjectList;
var
  lList: TIntfObjList;
  i: Integer;
begin
  TTrackedIntfObj.LiveCount := 0;
  lList := TIntfObjList.Create;
  try
    for i := 1 to 8 do
      lList.Add(TTrackedIntfObj.Create);
    lList.Count := 5;
    Check(30, TTrackedIntfObj.LiveCount = 5, 'SetCount released 3');
    lList.DeleteRange(1, 2);
    Check(31, TTrackedIntfObj.LiveCount = 3, 'DeleteRange released 2');
  finally
    lList.Free;
  end;
  Check(32, TTrackedIntfObj.LiveCount = 0, 'Free released remaining');
end;

procedure TestMaps;
var
  lIntMap: TIntIntMap;
  lDataMap: TIntIntfMap;
  lKeyMap: TIntfIntMap;
  lObjMap: TIntObjMap;
  lKeyObjMap: TIntfObjMap;
  lObj: TTrackedObj;
  lKey: TManagedKey;
  i: Integer;
begin
  lIntMap := TIntIntMap.Create;
  try
    for i := 1 to 10 do
      lIntMap.Add(i, i * 2);
    lIntMap.DeleteRange(2, 4);
    Check(40, lIntMap.Count = 7, 'TIntIntMap DeleteRange');
    lIntMap.Clear;
  finally
    lIntMap.Free;
  end;

  TTrackedIntfObj.LiveCount := 0;
  lDataMap := TIntIntfMap.Create;
  try
    for i := 1 to 6 do
      lDataMap.Add(i, TTrackedIntfObj.Create);
    lDataMap.DeleteRange(1, 2);
    Check(41, TTrackedIntfObj.LiveCount = 4, 'TIntIntfMap DeleteRange');
  finally
    lDataMap.Free;
  end;
  Check(42, TTrackedIntfObj.LiveCount = 0, 'TIntIntfMap Free');

  TTrackedIntfObj.LiveCount := 0;
  lKeyMap := TIntfIntMap.Create;
  try
    for i := 1 to 6 do
    begin
      lKey.Tag := i;
      lKey.Intf := TTrackedIntfObj.Create;
      lKeyMap.Add(lKey, i);
      lKey.Intf := nil;
    end;
    Check(43, TTrackedIntfObj.LiveCount = 6, 'TIntfIntMap 6 live');
    lKeyMap.Clear;
    Check(44, TTrackedIntfObj.LiveCount = 0, 'TIntfIntMap Clear');
  finally
    lKeyMap.Free;
  end;

  TTrackedObj.LiveCount := 0;
  lObjMap := TIntObjMap.Create(True);
  try
    for i := 1 to 6 do
      lObjMap.Add(i, TTrackedObj.Create);
    lObjMap.DeleteRange(1, 2);
    Check(45, TTrackedObj.LiveCount = 4, 'TIntObjMap owning DeleteRange');
  finally
    lObjMap.Free;
  end;
  Check(46, TTrackedObj.LiveCount = 0, 'TIntObjMap owning Free');

  TTrackedObj.LiveCount := 0;
  TTrackedIntfObj.LiveCount := 0;
  lObj := TTrackedObj.Create;
  lKeyObjMap := TIntfObjMap.Create(False);
  try
    for i := 1 to 4 do
    begin
      lKey.Tag := i;
      lKey.Intf := TTrackedIntfObj.Create;
      lKeyObjMap.Add(lKey, lObj);
      lKey.Intf := nil;
    end;
    Check(47, TTrackedIntfObj.LiveCount = 4, 'TIntfObjMap 4 keys live');
    lKeyObjMap.Clear;
    Check(48, TTrackedIntfObj.LiveCount = 0, 'TIntfObjMap non-owning still finalizes managed keys');
    Check(49, TTrackedObj.LiveCount = 1, 'TIntfObjMap non-owning preserves object');
  finally
    lKeyObjMap.Free;
    lObj.Free;
  end;
end;

procedure TestCustomDerefSubclasses;
var
  lFPS: TCustomFPSList;
  lBytes: TCustomByteList;
  lObjs: TCustomObjList;
  lDummy: Byte;
  lObj: TTrackedObj;
  lKey: TManagedKey;
  i: Integer;
begin
  { Subclass of TFPSList overriding Deref(Item) }
  lFPS := TCustomFPSList.Create(SizeOf(Byte));
  try
    lDummy := 1;
    for i := 1 to 6 do
      lFPS.Add(@lDummy);
    lFPS.Count := 4;
    Check(50, lFPS.DerefCount = 2, 'TCustomFPSList SetCount called Deref');
    lFPS.DeleteRange(1, 2);
    Check(51, lFPS.DerefCount = 4, 'TCustomFPSList DeleteRange called Deref');
    lFPS.Clear;
    Check(52, lFPS.DerefCount = 6, 'TCustomFPSList Clear called Deref');
  finally
    lFPS.Free;
  end;

  { Subclass of unmanaged TFPGList<Byte> overriding Deref(Item) }
  lBytes := TCustomByteList.Create;
  try
    for i := 1 to 6 do
      lBytes.Add(Byte(i));
    lBytes.Count := 4;
    Check(53, lBytes.DerefCount = 2, 'TCustomByteList SetCount called Deref');
    lBytes.DeleteRange(1, 2);
    Check(54, lBytes.DerefCount = 4, 'TCustomByteList DeleteRange called Deref');
    lBytes.Clear;
    Check(55, lBytes.DerefCount = 6, 'TCustomByteList Clear called Deref');
  finally
    lBytes.Free;
  end;

  { Subclass of non-owning TFPGObjectList overriding Deref(Item) }
  lObj := TTrackedObj.Create;
  lObjs := TCustomObjList.Create(False);
  try
    for i := 1 to 4 do
      lObjs.Add(lObj);
    lObjs.Clear;
    Check(56, lObjs.DerefCount = 4, 'TCustomObjList Clear called Deref');
  finally
    lObjs.Free;
    lObj.Free;
  end;
end;

begin
  TestSetCountZeroing;
  TestManagedList;
  TestObjectList;
  TestInterfacedObjectList;
  TestMaps;
  TestCustomDerefSubclasses;
  Writeln('ok');
end.
