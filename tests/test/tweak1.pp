{ %skiptarget=amiga,amstradcpc,aros,atari,beos,embedded,emx,freertos,gba,go32v2,haiku,human68k,java,macosclassic,morphos,msdos,msxdos,nds,netware,netwlibc,os2,palmos,ps1,sinclairql,symbian,watcom,wdosx,wii,win16,zxspectrum }
{ An interface reference in a field of a class carrying System.WeakAttribute
  is not reference counted, and reads nil once the object it names is
  destroyed: whatever is stored into it, however many references name the
  object, and whichever of the object and the holder goes first. A field of
  a record with the attribute is not counted either (tweak10). }
program tweak1;

{$mode delphi}
{$modeswitch prefixedattributes}

uses
  TypInfo;

type
  IPing = interface
    ['{6E0C4A52-91D3-4F7B-A8C5-2D3E4F5A6B01}']
    function Ping: LongInt;
  end;

  TObj = class(TInterfacedObject, IPing)
    function Ping: LongInt;
  end;

  { counts its references itself }
  TOwnCount = class(TObject, IPing)
    AddRefs, Releases: LongInt;
    function QueryInterface({$ifdef FPC_HAS_CONSTREF}constref{$else}const{$endif} aIID: TGuid; out aObj): LongInt; {$ifndef WINDOWS}cdecl{$else}stdcall{$endif};
    function _AddRef: LongInt; {$ifndef WINDOWS}cdecl{$else}stdcall{$endif};
    function _Release: LongInt; {$ifndef WINDOWS}cdecl{$else}stdcall{$endif};
    function Ping: LongInt;
  end;

  { answers through an object it holds, which asks it for everything else }
  TInner = class(TAggregatedObject, IPing)
    function Ping: LongInt;
  end;

  TOuter = class(TInterfacedObject, IPing)
    FInner: TInner;
    constructor Create;
    destructor Destroy; override;
    property Inner: TInner read FInner implements IPing;
  end;

  TMarkAttribute = class(TCustomAttribute)
    constructor Create;
  end;

  THolder = class
  public
    Strong: IPing;
    [Weak] Faint: IPing;
    [TMark, Weak] Both: IPing;
    [Weak] First, Second: IPing;
  private
    [Weak] FBacking: IPing;
  public
    property Backed: IPing read FBacking write FBacking;
    procedure SetFaint(const aValue: IPing);
  end;

  TChild = class(THolder)
    [Weak] Extra: IPing;
    procedure SetInherited(const aValue: IPing);
  end;

  { one field, at the offset of TNumber's; both live in gSlab }
  TOne = class
    [Weak] Faint: IPing;
    class function NewInstance: TObject; override;
    procedure FreeInstance; override;
  end;

  TNumber = class
    Number: PtrUInt;
    class function NewInstance: TObject; override;
    procedure FreeInstance; override;
  end;

  { does not answer for its object }
  TDeaf = class(TOwnCount, IPing)
    function QueryInterface({$ifdef FPC_HAS_CONSTREF}constref{$else}const{$endif} aIID: TGuid; out aObj): LongInt; {$ifndef WINDOWS}cdecl{$else}stdcall{$endif};
  end;

  { a record with management operators beside a weak field }
  TTracked = record
    Tag: LongInt;
    class operator Initialize(var aRec: TTracked);
    class operator Finalize(var aRec: TTracked);
  end;

  TBeside = class
    Before: TTracked;
    [Weak] Faint: IPing;
    After: TTracked;
  end;

{$M+}
  TPublished = class
  private
    [Weak] FFaint: IPing;
  published
    property Faint: IPing read FFaint write FFaint;
  end;
{$M-}

  { names itself }
  TSelf = class(TInterfacedObject, IPing)
    [Weak] Me: IPing;
    function Ping: LongInt;
  end;

  TGen<T> = class
    [Weak] Faint: IPing;
    Value: T;
  end;

  TRec = record
    [Weak] Faint: IPing;
    Tail: IPing;
  end;

var
  gErrors: LongInt = 0;
  gDestroyed: LongInt = 0;
  gTracked: LongInt = 0;
  gPicked: LongInt = 0;
  gSlab: array[0..15] of PtrUInt;

function TObj.Ping: LongInt;
begin
  Result := 42;
end;

class function TOne.NewInstance: TObject;
begin
  Result := InitInstance(@gSlab);
end;

procedure TOne.FreeInstance;
begin
  CleanupInstance;
end;

class function TNumber.NewInstance: TObject;
begin
  Result := InitInstance(@gSlab);
end;

procedure TNumber.FreeInstance;
begin
  CleanupInstance;
end;

function TDeaf.QueryInterface({$ifdef FPC_HAS_CONSTREF}constref{$else}const{$endif} aIID: TGuid; out aObj): LongInt; {$ifndef WINDOWS}cdecl{$else}stdcall{$endif};
begin
  Pointer(aObj) := nil;
  if CompareByte(aIID, IObjectInstance, SizeOf(TGuid)) = 0 then
    Result := LongInt(E_NOINTERFACE)
  else
    Result := inherited QueryInterface(aIID, aObj);
end;

class operator TTracked.Initialize(var aRec: TTracked);
begin
  aRec.Tag := 7;
  Inc(gTracked);
end;

class operator TTracked.Finalize(var aRec: TTracked);
begin
  Dec(gTracked);
end;

function TOwnCount.QueryInterface({$ifdef FPC_HAS_CONSTREF}constref{$else}const{$endif} aIID: TGuid; out aObj): LongInt; {$ifndef WINDOWS}cdecl{$else}stdcall{$endif};
begin
  if GetInterface(aIID, aObj) then
    Result := S_OK
  else
    Result := LongInt(E_NOINTERFACE);
end;

function TOwnCount._AddRef: LongInt; {$ifndef WINDOWS}cdecl{$else}stdcall{$endif};
begin
  Inc(AddRefs);
  Result := 2;
end;

function TOwnCount._Release: LongInt; {$ifndef WINDOWS}cdecl{$else}stdcall{$endif};
begin
  Inc(Releases);
  Result := 1;
end;

function TOwnCount.Ping: LongInt;
begin
  Result := 43;
end;

function TInner.Ping: LongInt;
begin
  Result := 44;
end;

constructor TOuter.Create;
begin
  inherited Create;
  FInner := TInner.Create(Self);
end;

destructor TOuter.Destroy;
begin
  FInner.Free;
  Inc(gDestroyed);
  inherited Destroy;
end;

constructor TMarkAttribute.Create;
begin
end;

procedure THolder.SetFaint(const aValue: IPing);
begin
  Faint := aValue;
end;

procedure TChild.SetInherited(const aValue: IPing);
begin
  Faint := aValue;
  Both := aValue;
  Extra := aValue;
end;

function TSelf.Ping: LongInt;
begin
  Result := 45;
end;

procedure Check(aRow: LongInt; aGot, aWant: PtrInt);
begin
  if aGot <> aWant then
    begin
      Writeln('row ', aRow, ': got ', aGot, ', expected ', aWant);
      Inc(gErrors);
    end;
end;

function MakeObj: IPing;
begin
  Result := TObj.Create;
end;

{ the object lives as long as the result's temporary }
procedure StoreResult(aHolder: THolder);
begin
  aHolder.Faint := MakeObj;
  Check(60, Ord(Assigned(aHolder.Faint)), 1);
  Check(61, aHolder.Faint.Ping, 42);
end;

function Pick(aHolder: THolder): THolder;
begin
  Inc(gPicked);
  Result := aHolder;
end;

function Zero: LongInt;
begin
  Result := 0;
end;

{ the conversion's temporary holds a count to the end of this routine }
procedure StoreAs(aHolder: THolder; aObj: TObj);
begin
  aHolder.First := aObj as IPing;
end;

procedure Counts;
var
  lObj: TObj;
  lHolder, lOther: THolder;
  lChild: TChild;
  lStrong: IPing;
  lGen: TGen<LongInt>;
  lCount: LongInt;
begin
  lObj := TObj.Create;
  lObj._AddRef;
  lHolder := THolder.Create;
  lOther := THolder.Create;
  { stored, called through, read, cleared }
  lHolder.Faint := lObj;
  Check(1, lObj.RefCount, 1);
  Check(2, lHolder.Faint.Ping, 42);
  lStrong := lHolder.Faint;
  Check(3, lObj.RefCount, 2);
  lStrong := nil;
  Check(4, lObj.RefCount, 1);
  lHolder.Faint := nil;
  Check(5, lObj.RefCount, 1);
  Check(6, Ord(Assigned(lHolder.Faint)), 0);
  { beside a strong reference, and beside another attribute in one list }
  lHolder.Strong := lObj;
  Check(7, lObj.RefCount, 2);
  lHolder.Strong := nil;
  Check(8, lObj.RefCount, 1);
  lHolder.Both := lObj;
  Check(9, lObj.RefCount, 1);
  lHolder.First := lObj;
  lHolder.Second := lObj;
  Check(10, lObj.RefCount, 1);
  { from a weak one, from a strong one, from "as", through a method, a
    property and a descendant }
  lHolder.Faint := lObj;
  lOther.Faint := lHolder.Faint;
  Check(11, lObj.RefCount, 1);
  lStrong := lObj;
  lOther.Both := lStrong;
  lStrong := nil;
  Check(12, lObj.RefCount, 1);
  StoreAs(lOther, lObj);
  Check(13, lObj.RefCount, 1);
  lOther.SetFaint(lObj);
  lOther.Backed := lObj;
  Check(14, lObj.RefCount, 1);
  Check(15, lOther.Backed.Ping, 42);
  lChild := TChild.Create;
  lChild.SetInherited(lObj);
  Check(16, lObj.RefCount, 1);
  lGen := TGen<LongInt>.Create;
  lGen.Faint := lObj;
  Check(17, lObj.RefCount, 1);
  { Finalize forgets it and leaves the count }
  lOther.Backed := nil;
  Check(18, lObj.RefCount, 1);
  Finalize(lOther.Faint);
  Check(19, lObj.RefCount, 1);
  Check(20, Ord(Assigned(lOther.Faint)), 0);
  { and so does its form with a count, which leaves it for a count of 0 }
  lOther.Faint := lObj;
  lCount := 0;
  Finalize(lOther.Faint, lCount);
  Check(31, Ord(Assigned(lOther.Faint)), 1);
  lCount := -1;
  Finalize(lOther.Faint, lCount);
  Check(35, Ord(Assigned(lOther.Faint)), 1);
  lCount := 1;
  Finalize(lOther.Faint, lCount);
  Check(32, Ord(Assigned(lOther.Faint)), 0);
  Check(33, lObj.RefCount, 1);
  lOther.Faint := lObj;
  lCount := 5;
  Finalize(lOther.Faint, lCount);
  Check(36, Ord(Assigned(lOther.Faint)), 0);
  Check(37, lObj.RefCount, 1);
  { the holder's expression is evaluated once whatever the count }
  gPicked := 0;
  Finalize(Pick(lOther).Faint, Zero);
  Check(38, gPicked, 1);
  Finalize(Pick(lOther).Faint, 1);
  Check(39, gPicked, 2);
  { a holder that goes first is not touched afterwards }
  lOther.Free;
  Check(21, lObj.RefCount, 1);
  { the object goes: every reference to it reads nil }
  Check(22, lObj._Release, 0);
  Check(23, Ord(Assigned(lHolder.Faint)), 0);
  Check(24, Ord(Assigned(lHolder.Both)), 0);
  Check(25, Ord(Assigned(lHolder.First)), 0);
  Check(26, Ord(Assigned(lHolder.Second)), 0);
  Check(27, Ord(Assigned(lChild.Faint)), 0);
  Check(28, Ord(Assigned(lChild.Both)), 0);
  Check(34, Ord(Assigned(lChild.Extra)), 0);
  Check(29, Ord(Assigned(lGen.Faint)), 0);
  lGen.Free;
  lChild.Free;
  { a function result: gone with its temporary, at the end of that routine }
  StoreResult(lHolder);
  Check(30, Ord(Assigned(lHolder.Faint)), 0);
  lHolder.Free;
end;

procedure TwoObjects;
var
  lFirst, lSecond: TObj;
  lHolder: THolder;
  lStrong: IPing;
  lRaw: Pointer;
begin
  lFirst := TObj.Create;
  lFirst._AddRef;
  lSecond := TObj.Create;
  lSecond._AddRef;
  lStrong := lSecond;
  lRaw := Pointer(lStrong);
  lStrong := nil;
  lHolder := THolder.Create;
  lHolder.Faint := lFirst;
  lHolder.Both := lFirst;
  { it names the second one now: the first one's end leaves it }
  lHolder.Faint := lSecond;
  lFirst._Release;
  Check(40, Ord(Pointer(lHolder.Faint) = lRaw), 1);
  Check(41, Ord(Assigned(lHolder.Both)), 0);
  Check(42, lSecond.RefCount, 1);
  lSecond._Release;
  Check(43, Ord(Assigned(lHolder.Faint)), 0);
  lHolder.Free;
end;

procedure OwnCount;
var
  lOwn: TOwnCount;
  lHolder: THolder;
  lStrong: IPing;
  lBefore: LongInt;
begin
  lOwn := TOwnCount.Create;
  lHolder := THolder.Create;
  lStrong := lOwn;
  lBefore := lOwn.AddRefs;
  lHolder.Faint := lStrong;
  lHolder.Both := lHolder.Faint;
  Check(50, lOwn.AddRefs, lBefore);
  Check(51, lHolder.Faint.Ping, 43);
  lStrong := nil;
  Check(54, lOwn.AddRefs, lOwn.Releases);
  lOwn.Free;
  Check(52, Ord(Assigned(lHolder.Faint)), 0);
  Check(53, Ord(Assigned(lHolder.Both)), 0);
  lHolder.Free;
end;

procedure Delegated;
var
  lOuter: TOuter;
  lKeep: IPing;
  lHolder: THolder;
begin
  lOuter := TOuter.Create;
  lKeep := lOuter;
  lHolder := THolder.Create;
  lHolder.Faint := lKeep;
  Check(70, lHolder.Faint.Ping, 44);
  Check(71, lOuter.RefCount, 1);
  lKeep := nil;
  Check(72, gDestroyed, 1);
  Check(73, Ord(Assigned(lHolder.Faint)), 0);
  lHolder.Free;
end;

procedure SelfNamed;
var
  lSelf: TSelf;
  lKeep: IPing;
begin
  lSelf := TSelf.Create;
  lKeep := lSelf;
  lSelf.Me := lKeep;
  Check(80, lSelf.RefCount, 1);
  Check(81, lSelf.Me.Ping, 45);
  lKeep := nil;
end;

{ more references and more objects than the first tables and the first block
  of entries hold }
procedure Many;
const
  cCount = 5000;
var
  lObj: TObj;
  lObjs: array of TObj;
  lHolders: array of THolder;
  lIndex, lLeft: LongInt;
  lStrong: IPing;
  lRaw: Pointer;
begin
  lObj := TObj.Create;
  lObj._AddRef;
  lStrong := lObj;
  lRaw := Pointer(lStrong);
  lStrong := nil;
  SetLength(lHolders, cCount);
  SetLength(lObjs, cCount);
  for lIndex := 0 to cCount - 1 do
    begin
      lHolders[lIndex] := THolder.Create;
      lHolders[lIndex].Faint := lObj;
      lObjs[lIndex] := TObj.Create;
      lObjs[lIndex]._AddRef;
      lHolders[lIndex].Both := lObjs[lIndex];
    end;
  Check(90, lObj.RefCount, 1);
  { every other object goes, then every third holder }
  for lIndex := 0 to cCount - 1 do
    if not Odd(lIndex) then
      lObjs[lIndex]._Release;
  lLeft := 0;
  for lIndex := 0 to cCount - 1 do
    begin
      if Assigned(lHolders[lIndex].Both) <> Odd(lIndex) then
        Inc(lLeft);
      if Pointer(lHolders[lIndex].Faint) <> lRaw then
        Inc(lLeft);
    end;
  Check(91, lLeft, 0);
  for lIndex := 0 to cCount - 1 do
    if lIndex mod 3 = 0 then
      begin
        lHolders[lIndex].Free;
        lHolders[lIndex] := nil;
      end;
  lObj._Release;
  lLeft := 0;
  for lIndex := 0 to cCount - 1 do
    if Assigned(lHolders[lIndex]) then
      begin
        if Assigned(lHolders[lIndex].Faint) then
          Inc(lLeft);
        if Assigned(lHolders[lIndex].Both) <> Odd(lIndex) then
          Inc(lLeft);
      end;
  Check(92, lLeft, 0);
  for lIndex := 0 to cCount - 1 do
    begin
      if Odd(lIndex) then
        lObjs[lIndex]._Release;
      if Assigned(lHolders[lIndex]) then
        begin
          if Assigned(lHolders[lIndex].Both) then
            Inc(lLeft);
          lHolders[lIndex].Free;
        end;
    end;
  Check(93, lLeft, 0);
end;

{ a holder's memory is another object's afterwards: the reference that was
  there is forgotten with the holder, also one zeroed by a plain store }
procedure Reused;
var
  lObj: TObj;
  lOne: TOne;
  lNumber: TNumber;
  lRound: LongInt;
  lAddress: Pointer;
begin
  for lRound := 0 to 1 do
    begin
      lObj := TObj.Create;
      lObj._AddRef;
      lOne := TOne.Create;
      lOne.Faint := lObj;
      lAddress := @lOne.Faint;
      if lRound = 1 then
        PPointer(lAddress)^ := nil;
      lOne.Free;
      lNumber := TNumber.Create;
      lNumber.Number := 12345;
      Check(98, Ord(Pointer(@lNumber.Number) = lAddress), 1);
      lObj._Release;
      Check(100 + lRound, lNumber.Number, 12345);
      lNumber.Free;
    end;
end;

{ an interface that does not answer for its object is stored uncounted and
  is not told of the object's end }
procedure Deaf;
var
  lDeaf: TDeaf;
  lHolder: THolder;
  lStrong: IPing;
  lBefore: LongInt;
begin
  lDeaf := TDeaf.Create;
  lHolder := THolder.Create;
  lStrong := lDeaf;
  lBefore := lDeaf.AddRefs;
  lHolder.Faint := lStrong;
  Check(120, lDeaf.AddRefs, lBefore);
  Check(121, lHolder.Faint.Ping, 43);
  lBefore := lDeaf.Releases;
  lHolder.Faint := nil;
  Check(122, lDeaf.Releases, lBefore);
  lStrong := nil;
  lHolder.Free;
  lDeaf.Free;
end;

{ records with management operators around the weak field are initialized
  and finalized once each, and the reference is forgotten with the holder }
procedure Beside;
var
  lObj: TObj;
  lBeside: TBeside;
begin
  lObj := TObj.Create;
  lObj._AddRef;
  lBeside := TBeside.Create;
  Check(130, gTracked, 2);
  Check(131, lBeside.Before.Tag + lBeside.After.Tag, 14);
  lBeside.Faint := lObj;
  Check(132, lObj.RefCount, 1);
  lBeside.Free;
  Check(133, gTracked, 0);
  Check(134, lObj._Release, 0);
end;

{ a published property over the field, written through its type information }
procedure ByTypeInfo;
var
  lFirst, lSecond: TObj;
  lPublished: TPublished;
  lStrong: IPing;
begin
  lFirst := TObj.Create;
  lFirst._AddRef;
  lSecond := TObj.Create;
  lSecond._AddRef;
  lPublished := TPublished.Create;
  lStrong := lFirst;
  SetInterfaceProp(lPublished, 'Faint', lStrong);
  lStrong := lSecond;
  SetInterfaceProp(lPublished, 'Faint', lStrong);
  lStrong := nil;
  Check(140, lFirst.RefCount, 1);
  Check(141, lSecond.RefCount, 1);
  lFirst._Release;
  Check(142, Ord(Assigned(lPublished.Faint)), 1);
  lSecond._Release;
  Check(143, Ord(Assigned(lPublished.Faint)), 0);
  lPublished.Free;
end;

{ zeroed by a plain store and assigned again: it names the second object
  only }
procedure Overwritten;
var
  lFirst, lSecond: TObj;
  lOne: TOne;
begin
  lFirst := TObj.Create;
  lFirst._AddRef;
  lSecond := TObj.Create;
  lSecond._AddRef;
  lOne := TOne.Create;
  lOne.Faint := lFirst;
  PPointer(@lOne.Faint)^ := nil;
  lOne.Faint := lSecond;
  lFirst._Release;
  Check(105, Ord(Assigned(lOne.Faint)), 1);
  lSecond._Release;
  Check(106, Ord(Assigned(lOne.Faint)), 0);
  lOne.Free;
end;

{ a record's field is not counted, nor is its copy, and both read nil }
procedure InRecord;
var
  lObj: TObj;
  lRec, lCopy: TRec;
begin
  lObj := TObj.Create;
  lObj._AddRef;
  lRec.Faint := lObj;
  Check(110, lObj.RefCount, 1);
  lCopy := lRec;
  Check(111, lObj.RefCount, 1);
  Check(112, lObj._Release, 0);
  Check(113, Ord(Assigned(lRec.Faint) or Assigned(lCopy.Faint)), 0);
end;

begin
  Counts;
  TwoObjects;
  OwnCount;
  Delegated;
  SelfNamed;
  Many;
  Reused;
  Deaf;
  Beside;
  ByTypeInfo;
  Overwritten;
  InRecord;
  if gErrors <> 0 then
    Halt(1);
  Writeln('ok');
end.
