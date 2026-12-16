{ %skiptarget=amiga,amstradcpc,aros,atari,beos,embedded,emx,freertos,gba,go32v2,haiku,human68k,java,macosclassic,morphos,msdos,msxdos,nds,netware,netwlibc,os2,palmos,ps1,sinclairql,symbian,watcom,wdosx,wii,win16,zxspectrum }
{ Records holding an interface field with System.WeakAttribute can be moved
  as raw bytes: by System.Move, by a sort that swaps them with Move, and by
  the in-place paths of dynamic arrays. Every moved record stays uncounted,
  reads nil once its object is destroyed, and the memory around it is left
  untouched. }
program tweak17;

{$mode objfpc}{$H+}
{$modeswitch prefixedattributes}
{$modeswitch advancedrecords}

type
  IPing = interface
    ['{3B7E2C41-8D5A-4F06-9E13-7A2B4C6D8E01}']
    function Tag: LongInt;
  end;

  TObj = class(TInterfacedObject, IPing)
  private
    FTag: LongInt;
  public
    constructor Create(aTag: LongInt);
    function Tag: LongInt;
  end;

  TRec = record
    Before: PtrUInt;
    [Weak] Faint: IPing;
    Key: LongInt;
    After: PtrUInt;
  end;

const
  cCount = 24;
  cObjects = 4;
  cGuard = PtrUInt($A5A5A5A5);

type
  TRecs = array[0..cCount - 1] of TRec;
  TRecList = array of TRec;

var
  gErrors: LongInt = 0;
  gObjs: array[0..cObjects - 1] of IPing;
  gLive: array[0..cObjects - 1] of Boolean;
  gSource, gMoved: TRecs;
  gBefore, gAfter: array[0..7] of PtrUInt;

constructor TObj.Create(aTag: LongInt);
begin
  inherited Create;
  FTag := aTag;
end;

function TObj.Tag: LongInt;
begin
  Result := FTag;
end;

procedure Check(aRow: LongInt; aOk: Boolean);
begin
  if not aOk then
  begin
    Writeln('row ', aRow, ' failed');
    Inc(gErrors);
  end;
end;

{ the record names the object of its key, or reads nil once that is gone,
  and its guards are intact }
function Sound(const aRec: TRec): Boolean;
var
  lObj: LongInt;
begin
  lObj := aRec.Key mod cObjects;
  Result := (aRec.Before = cGuard) and (aRec.After = cGuard);
  if gLive[lObj] then
    Result := Result and (aRec.Faint <> nil) and (aRec.Faint.Tag = lObj)
  else
    Result := Result and (aRec.Faint = nil);
end;

function AllSound(const aRecs: array of TRec): Boolean;
var
  i: LongInt;
begin
  Result := True;
  for i := 0 to High(aRecs) do
    if not Sound(aRecs[i]) then
      Result := False;
end;

function GuardsIntact: Boolean;
var
  i: LongInt;
begin
  Result := True;
  for i := 0 to High(gBefore) do
    if (gBefore[i] <> cGuard) or (gAfter[i] <> cGuard) then
      Result := False;
end;

function RefCount(aIndex: LongInt): LongInt;
begin
  Result := (gObjs[aIndex] as TObj).RefCount;
end;

{ sorts by Key, exchanging records as raw bytes }
procedure RawSort(var aRecs: TRecs);
var
  lTemp: array[0..SizeOf(TRec) - 1] of Byte;
  i, j: LongInt;
begin
  for i := 1 to High(aRecs) do
  begin
    j := i;
    while (j > 0) and (aRecs[j - 1].Key > aRecs[j].Key) do
    begin
      Move(aRecs[j], lTemp, SizeOf(TRec));
      Move(aRecs[j - 1], aRecs[j], SizeOf(TRec));
      Move(lTemp, aRecs[j - 1], SizeOf(TRec));
      Dec(j);
    end;
  end;
end;

procedure Fill;
var
  i: LongInt;
begin
  for i := 0 to High(gBefore) do
  begin
    gBefore[i] := cGuard;
    gAfter[i] := cGuard;
  end;
  for i := 0 to cObjects - 1 do
  begin
    gObjs[i] := TObj.Create(i);
    gLive[i] := True;
  end;
  for i := 0 to cCount - 1 do
  begin
    gSource[i].Before := cGuard;
    gSource[i].After := cGuard;
    { every key once, in a scrambled order }
    gSource[i].Key := (i * 7) mod cCount;
    gSource[i].Faint := gObjs[gSource[i].Key mod cObjects];
  end;
end;

procedure DropObject(aIndex: LongInt);
begin
  gLive[aIndex] := False;
  gObjs[aIndex] := nil;
end;

procedure Raw;
var
  i: LongInt;
begin
  Fill;
  Check(1, AllSound(gSource));
  Check(2, RefCount(0) = 1);
  { the records change place; the source is given up }
  Move(gSource, gMoved, SizeOf(gMoved));
  FillChar(gSource, SizeOf(gSource), 0);
  Check(3, AllSound(gMoved));
  RawSort(gMoved);
  for i := 0 to cCount - 1 do
    Check(4, gMoved[i].Key = i);
  Check(5, AllSound(gMoved));
  { overlapping moves, by one record up and back }
  Move(gMoved[0], gMoved[1], (cCount - 1) * SizeOf(TRec));
  Move(gMoved[1], gMoved[0], (cCount - 1) * SizeOf(TRec));
  { the last record was overwritten by its neighbour's bytes: put it back }
  FillChar(gMoved[cCount - 1], SizeOf(TRec), 0);
  gMoved[cCount - 1].Before := cGuard;
  gMoved[cCount - 1].After := cGuard;
  gMoved[cCount - 1].Key := cCount - 1;
  gMoved[cCount - 1].Faint := gObjs[(cCount - 1) mod cObjects];
  Check(6, AllSound(gMoved));
  for i := 0 to cObjects - 1 do
    Check(7, RefCount(i) = 1);
  DropObject(1);
  Check(8, AllSound(gMoved));
  DropObject(2);
  Check(9, AllSound(gMoved));
  { a record whose object is gone is assigned again }
  gMoved[1].Faint := gObjs[0];
  gMoved[1].Key := 0;
  Check(10, Sound(gMoved[1]));
  DropObject(0);
  DropObject(3);
  Check(11, AllSound(gMoved));
  Check(12, GuardsIntact);
  Finalize(gMoved);
  FillChar(gMoved, SizeOf(gMoved), 0);
end;

procedure DynArrays;
var
  lArr, lOther: TRecList;
  lRec: TRec;
  i: LongInt;
begin
  Fill;
  SetLength(lArr, cCount);
  for i := 0 to cCount - 1 do
    lArr[i] := gSource[i];
  Finalize(gSource);
  FillChar(gSource, SizeOf(gSource), 0);
  Check(20, AllSound(lArr));
  { grown and shrunk in place, elements deleted and inserted }
  SetLength(lArr, 4 * cCount);
  SetLength(lArr, cCount);
  Delete(lArr, 0, 3);
  lRec := lArr[5];
  Insert(lRec, lArr, 0);
  lOther := Concat(lArr, lArr);
  Check(21, AllSound(lArr) and AllSound(lOther));
  for i := 0 to cObjects - 1 do
    Check(22, RefCount(i) = 1);
  DropObject(0);
  DropObject(3);
  Check(23, AllSound(lArr) and AllSound(lOther));
  lOther := nil;
  DropObject(1);
  DropObject(2);
  Check(24, AllSound(lArr));
  lArr := nil;
  Check(25, GuardsIntact);
end;

begin
  Raw;
  DynArrays;
  if gErrors <> 0 then
    Halt(1);
  Writeln('ok');
end.
