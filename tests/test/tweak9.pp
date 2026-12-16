{ %skiptarget=amiga,amstradcpc,aros,atari,beos,embedded,emx,freertos,gba,go32v2,haiku,human68k,java,macosclassic,morphos,msdos,msxdos,nds,netware,netwlibc,os2,palmos,ps1,sinclairql,symbian,watcom,wdosx,wii,win16,zxspectrum }
{ A local or global interface variable carrying System.WeakAttribute is not
  reference counted and reads nil once the object it names is destroyed. The
  routine forgets such a local when it ends, also when an exception leaves
  it, so the destruction of the object afterwards writes nothing into the
  stack. A threadvar with the attribute is a weak reference too. }
program tweak9;

{$mode delphi}
{$modeswitch prefixedattributes}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences}

uses
  SysUtils;

type
  IPing = interface
    ['{6E0C4A52-91D3-4F7B-A8C5-2D3E4F5A6B09}']
    function Ping: LongInt;
    function Refs: LongInt;
  end;

  TObj = class(TInterfacedObject, IPing)
    destructor Destroy; override;
    function Ping: LongInt;
    function Refs: LongInt;
  end;

  TProbeFrame = array[0..255] of Pointer;

var
  gDestroyed: LongInt;
  [Weak] gFaint: IPing;
  [Weak] gInit: IPing = nil;
  [Weak] gOne, gTwo: IPing;

threadvar
  [Weak] tFaint: IPing;

destructor TObj.Destroy;
begin
  Inc(gDestroyed);
  inherited Destroy;
end;

function TObj.Ping: LongInt;
begin
  Result := 1;
end;

function TObj.Refs: LongInt;
begin
  Result := RefCount;
end;

procedure Check(aOk: Boolean; aCode: LongInt; const aWhat: string);
begin
  if not aOk then
  begin
    Writeln('failed ', aCode, ': ', aWhat);
    Halt(aCode);
  end;
end;

function Count(const aRef: IPing): LongInt;
begin
  { the parameter is const: it adds no count of its own }
  Result := aRef.Refs;
end;

{ a local, written and read, then its object goes while the routine runs }
procedure Local;
var
  [Weak] lFaint: IPing;
  lStrong: IPing;
  lDestroyed: LongInt;
begin
  lStrong := TObj.Create;
  lFaint := lStrong;
  Check(Count(lStrong) = 1, 1, 'a weak local does not count');
  Check(lFaint.Ping = 1, 2, 'a call through a weak local');
  lStrong := lFaint;
  Check(Count(lStrong) = 1, 3, 'strong from weak counts, the old strong one released');
  lDestroyed := gDestroyed;
  lStrong := nil;
  Check(gDestroyed = lDestroyed + 1, 4, 'the object goes with its last strong reference');
  Check(lFaint = nil, 5, 'the weak local reads nil');
end;

{ a weak local still assigned when the routine ends }
procedure LocalLeft(const aRef: IPing);
var
  [Weak] lFaint: IPing;
begin
  lFaint := aRef;
end;

{ a weak local still assigned when an exception leaves the routine }
procedure LocalRaises(const aRef: IPing);
var
  [Weak] lFaint: IPing;
begin
  lFaint := aRef;
  raise Exception.Create('leaving');
end;

{ the object goes while this frame lies where the routines above had theirs:
  a registration they left behind would write into it }
function FrameUntouched(var aStrong: IPing): Boolean;
var
  lFrame: TProbeFrame;
  lIdx: LongInt;
begin
  for lIdx := Low(lFrame) to High(lFrame) do
    lFrame[lIdx] := Pointer(PtrUInt($5A5A5A5A));
  aStrong := nil;
  Result := True;
  for lIdx := Low(lFrame) to High(lFrame) do
    if lFrame[lIdx] <> Pointer(PtrUInt($5A5A5A5A)) then
      Result := False;
end;

procedure Recurse(aDepth: LongInt; var aStrong: IPing);
var
  [Weak] lFaint: IPing;
begin
  lFaint := aStrong;
  if aDepth > 0 then
    Recurse(aDepth - 1, aStrong)
  else
  begin
    aStrong := nil;
    Check(lFaint = nil, 20, 'the deepest frame reads nil');
  end;
  Check(lFaint = nil, 21, 'each frame reads nil');
end;

procedure Nested;
var
  [Weak] lFaint: IPing;
  lStrong: IPing;

  procedure SetIt;
  begin
    lFaint := lStrong;
  end;

begin
  lStrong := TObj.Create;
  SetIt;
  Check(Count(lStrong) = 1, 30, 'a nested routine stores into the weak local');
  lStrong := nil;
  Check(lFaint = nil, 31, 'and it reads nil');
end;

type
  TGetPing = reference to function: IPing;

{ the getter's result is a temporary of this routine, released when it returns }
function ReadsNil(const aGet: TGetPing): Boolean;
begin
  Result := aGet() = nil;
end;

procedure Captured;
var
  [Weak] lFaint: IPing;
  lStrong: IPing;
  lSet: reference to procedure;
  lGet: TGetPing;
  lObj: TObj;
begin
  lObj := TObj.Create;
  lStrong := lObj;
  lSet := procedure begin lFaint := lStrong; end;
  lGet := function: IPing begin Result := lFaint; end;
  lSet();
  Check(lObj.RefCount = 1, 40, 'a captured weak local does not count');
  Check(not ReadsNil(lGet), 41, 'read through the capture');
  lStrong := nil;
  Check(ReadsNil(lGet), 42, 'a captured weak local reads nil');
end;

function MakeObj: IPing;
begin
  Result := TObj.Create;
end;

procedure FromFunction;
var
  [Weak] lFaint: IPing;
begin
  lFaint := MakeObj();
  Check(lFaint <> nil, 50, 'a function result stored into a weak local');
end;

{ not inlined: inlined, the local would be a temporary that counts }
function InlineWeak(var aRef: IPing): Boolean; inline;
var
  [Weak] lFaint: IPing;
begin
  lFaint := aRef;
  aRef := nil;
  Result := lFaint = nil;
end;

procedure FinalizeLocal;
var
  [Weak] lFaint: IPing;
  lStrong: IPing;
begin
  lStrong := TObj.Create;
  lFaint := lStrong;
  Finalize(lFaint);
  Check((lFaint = nil) and (Count(lStrong) = 1), 60, 'Finalize of a weak local');
end;

var
  lStrong: IPing;
  lDestroyed: LongInt;
begin
  Local;

  { the routine forgot its local when it ended }
  lStrong := TObj.Create;
  LocalLeft(lStrong);
  Check(Count(lStrong) = 1, 6, 'a weak local left assigned did not count');
  Check(FrameUntouched(lStrong), 7, 'a weak local is forgotten when its routine ends');

  { and when an exception left it }
  lStrong := TObj.Create;
  try
    LocalRaises(lStrong);
  except
    on E: Exception do
      ;
  end;
  Check(Count(lStrong) = 1, 8, 'a weak local left by an exception did not count');
  Check(FrameUntouched(lStrong), 9, 'a weak local is forgotten when an exception leaves its routine');

  { globals }
  lStrong := TObj.Create;
  gFaint := lStrong;
  gInit := lStrong;
  gOne := lStrong;
  gTwo := gOne;
  Check(Count(lStrong) = 1, 10, 'weak globals do not count');
  lDestroyed := gDestroyed;
  lStrong := nil;
  Check(gDestroyed = lDestroyed + 1, 11, 'the object goes');
  Check((gFaint = nil) and (gInit = nil) and (gOne = nil) and (gTwo = nil), 12, 'weak globals read nil');

  lStrong := TObj.Create;
  Recurse(3, lStrong);
  Nested;
  Captured;

  lDestroyed := gDestroyed;
  FromFunction;
  Check(gDestroyed = lDestroyed + 1, 51, 'the function result goes with the routine');

  lStrong := TObj.Create;
  Check(InlineWeak(lStrong), 55, 'an inline routine with a weak local');
  FinalizeLocal;

  { a threadvar }
  lStrong := TObj.Create;
  tFaint := lStrong;
  Check(Count(lStrong) = 1, 70, 'a weak threadvar does not count');
  Check(tFaint.Ping = 1, 71, 'a call through a weak threadvar');
  lStrong := nil;
  Check(tFaint = nil, 72, 'a weak threadvar reads nil');

  Writeln('ok');
end.
