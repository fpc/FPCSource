{ %skiptarget=amiga,amstradcpc,aros,atari,beos,embedded,emx,freertos,gba,go32v2,haiku,human68k,java,macosclassic,morphos,msdos,msxdos,nds,netware,netwlibc,os2,palmos,ps1,sinclairql,symbian,watcom,wdosx,wii,win16,zxspectrum }
{ The fgl lists and maps accept items, keys and data that hold a reference
  with System.WeakAttribute: moving them in memory keeps the reference
  uncounted, and it reads nil once its object is destroyed. An item type that
  holds an ordinary interface reference is kept as well. }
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

  TWeakRecList = specialize TFPGList<TWeakRec>;
  TStrongRecList = specialize TFPGList<TStrongRec>;
  TIntWeakRecMap = specialize TFPGMap<LongInt, TWeakRec>;
  TWeakRecObjectMap = specialize TFPGMapObject<TWeakRec, TObject>;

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
  gObjs: array[0..3] of IInterface;

procedure Check(aRow: LongInt; aOk: Boolean);
begin
  if not aOk then
  begin
    Writeln('row ', aRow, ' failed');
    Inc(gErrors);
  end;
end;

function RefCount(aIndex: LongInt): LongInt;
begin
  Result := (gObjs[aIndex] as TInterfacedObject).RefCount;
end;

function MakeRec(aTag: LongInt): TWeakRec;
begin
  Result.Faint := gObjs[aTag];
  Result.Tag := aTag;
end;

procedure MakeObjects;
var
  i: LongInt;
begin
  for i := 0 to High(gObjs) do
    gObjs[i] := TInterfacedObject.Create;
end;

{ every item names the object of its tag, or reads nil once that is gone }
function ItemsNameTheirObjects(aList: TWeakRecList): Boolean;
var
  i: LongInt;
begin
  Result := True;
  for i := 0 to aList.Count - 1 do
    if aList[i].Faint <> gObjs[aList[i].Tag] then
      Result := False;
end;

function CompareDown(const aLeft, aRight: TWeakRec): Integer;
begin
  Result := aRight.Tag - aLeft.Tag;
end;

procedure Lists;
var
  lList: TWeakRecList;
  i: LongInt;
begin
  MakeObjects;
  lList := TWeakRecList.Create;
  for i := 1 to 3 do
    lList.Add(MakeRec(i));
  lList.Insert(0, MakeRec(0));
  Check(1, RefCount(0) = 1);
  Check(2, ItemsNameTheirObjects(lList));
  lList.Exchange(0, 3);
  lList.Move(1, 2);
  lList.Sort(@CompareDown);
  Check(3, (lList[0].Tag = 3) and (lList[3].Tag = 0));
  Check(4, ItemsNameTheirObjects(lList));
  gObjs[2] := nil;
  Check(5, ItemsNameTheirObjects(lList));
  lList.Delete(0);
  Check(6, ItemsNameTheirObjects(lList) and (lList.Count = 3));
  for i := 0 to High(gObjs) do
    if Assigned(gObjs[i]) then
      Check(7, RefCount(i) = 1);
  gObjs[0] := nil;
  Check(8, ItemsNameTheirObjects(lList));
  lList.Free;
  for i := 0 to High(gObjs) do
    gObjs[i] := nil;
end;

procedure Maps;
var
  lMap: TIntWeakRecMap;
  lObjMap: TWeakRecObjectMap;
  i: LongInt;
begin
  MakeObjects;
  lMap := TIntWeakRecMap.Create;
  lMap.Sorted := True;
  lMap.Add(3, MakeRec(3));
  lMap.Add(1, MakeRec(1));
  lMap.Add(2, MakeRec(2));
  lMap.Add(0, MakeRec(0));
  Check(10, (lMap.Keys[0] = 0) and (lMap.Data[3].Faint = gObjs[3]));
  gObjs[1] := nil;
  Check(11, lMap.KeyData[1].Faint = nil);
  Check(12, lMap.KeyData[2].Faint = gObjs[2]);
  lMap.Remove(0);
  Check(13, (lMap.Count = 3) and (lMap.Data[0].Faint = nil) and (lMap.Data[2].Faint = gObjs[3]));
  lMap.Free;

  lObjMap := TWeakRecObjectMap.Create(True);
  lObjMap.Sorted := True;
  for i := 3 downto 2 do
    lObjMap.Add(MakeRec(i), TObject.Create);
  lObjMap.Add(MakeRec(0), TObject.Create);
  Check(14, (lObjMap.Keys[0].Tag = 0) and (lObjMap.Keys[2].Faint = gObjs[3]));
  gObjs[3] := nil;
  Check(15, (lObjMap.Keys[2].Faint = nil) and (lObjMap.Keys[1].Faint = gObjs[2]));
  lObjMap.Free;
  for i := 0 to High(gObjs) do
    gObjs[i] := nil;
end;

procedure Strong;
var
  lStrong: TStrongRecList;
  lRec: TStrongRec;
begin
  lStrong := TStrongRecList.Create;
  lRec.Strong := TInterfacedObject.Create;
  lRec.Tag := 5;
  lStrong.Add(lRec);
  Check(30, (lStrong.Count = 1) and (lStrong[0].Tag = 5) and (lStrong[0].Strong = lRec.Strong));
  lStrong.Free;
end;

begin
  Lists;
  Maps;
  Strong;
  if gErrors <> 0 then
    Halt(1);
  Writeln('ok');
end.
