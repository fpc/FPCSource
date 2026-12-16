{ %TARGET=win32,win64,wince,linux }
{ %SKIPCPU=xtensa,sparc,sparc64 }
program tsafecallresult1;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

{ Where safecall returns an HRESULT, the callee of a safecall routine can be
  code in another language (a COM object, for instance) that writes the
  result into the slot it is given without releasing what the slot held. The
  caller must not leak that value. The callees here are such routines,
  reached through the safecall declarations' external names, or through the
  method table of an interface. }

uses
  SysUtils;

type
  TCounted = class(TInterfacedObject)
  end;

  ISource = interface(IUnknown)
    ['{6E1F2C0A-4B53-4D2E-9A6B-2C8D7E5F1A30}']
    function Get: IUnknown; safecall;
  end;

  TPascalSource = class(TInterfacedObject, ISource)
    function Get: IUnknown; safecall;
  end;

  { a record result, and its unmanaged twin for the callee }
  TPair = record
    s: AnsiString;
    i: IUnknown;
  end;
  TPairRaw = record
    s, i: pointer;
  end;

  { a record with management operators, which count }
  TMopRec = record
    x: longint;
    class operator Initialize(var r: TMopRec);
    class operator Finalize(var r: TMopRec);
  end;

  { such a record in an array field, and in an object's ancestor }
  TMopArrRec = record
    a: array[0..0] of TMopRec;
  end;
  TMopObjBase = object
    m: TMopRec;
  end;
  TMopObj = object(TMopObjBase)
    y: longint;
  end;

  TMopStatic = array[0..0] of TMopRec;

  TMopSource = class
    function GetMop: TMopRec; safecall;
    function GetMopArr: TMopArrRec; safecall;
    function GetMopObj: TMopObj; safecall;
    function GetMopStatic: TMopStatic; safecall;
  end;

  TIntfPair = array[0..1] of IUnknown;
  TIntfPairRaw = array[0..1] of pointer;

  { a managed record with a static field of its own type }
  TSelfRec = record
    Text: AnsiString;
  class var
    Inst: TSelfRec;
  end;

  { an object whose method table is filled by hand }
  TRawObject = record
    vmt: pointer;
    index: longint;
  end;

var
  Target, Other: TCounted;
  TargetIntf, OtherIntf: IUnknown;
  { second references: a release too many shows as a wrong count, not as a
    freed object }
  TargetKeep, OtherKeep: IUnknown;
  GlobalIntf: IUnknown;
  Text, TextKeep: AnsiString;
  UText, UTextKeep: UnicodeString;
  LastFlag, LastSource: longint;
  MopInits, MopFinals: longint;
  RawObjects: array[0..1] of TRawObject;
  Sources: array[0..1] of ISource;

{ hand the caller a new reference without touching what the slot held }
procedure MoveTarget(out ret: pointer);
var
  tmp: IUnknown;
begin
  tmp:=TargetIntf;
  ret:=pointer(tmp);
  pointer(tmp):=nil;
end;

function RawIntf(out ret: pointer): HRESULT; {$ifdef windows}stdcall{$else}cdecl{$endif}; [public, alias: '_TSAFECALLRESULT1_INTF'];
begin
  MoveTarget(ret);
  RawIntf:=0;
end;

function RawIntfFlag(flag: longint; out ret: pointer): HRESULT; {$ifdef windows}stdcall{$else}cdecl{$endif}; [public, alias: '_TSAFECALLRESULT1_FLAG'];
begin
  LastFlag:=flag;
  MoveTarget(ret);
  RawIntfFlag:=0;
end;

function RawStr(out ret: pointer): HRESULT; {$ifdef windows}stdcall{$else}cdecl{$endif}; [public, alias: '_TSAFECALLRESULT1_STR'];
var
  tmp: AnsiString;
begin
  tmp:=Text;
  ret:=pointer(tmp);
  pointer(tmp):=nil;
  RawStr:=0;
end;

function RawUStr(out ret: pointer): HRESULT; {$ifdef windows}stdcall{$else}cdecl{$endif}; [public, alias: '_TSAFECALLRESULT1_USTR'];
var
  tmp: UnicodeString;
begin
  tmp:=UText;
  ret:=pointer(tmp);
  pointer(tmp):=nil;
  RawUStr:=0;
end;

function RawStatic(out ret: TIntfPairRaw): HRESULT; {$ifdef windows}stdcall{$else}cdecl{$endif}; [public, alias: '_TSAFECALLRESULT1_STATIC'];
begin
  MoveTarget(ret[0]);
  MoveTarget(ret[1]);
  RawStatic:=0;
end;

{ fails without writing the slot (var: nothing is put in the slot on entry) }
function RawFail(var ret: pointer): HRESULT; {$ifdef windows}stdcall{$else}cdecl{$endif}; [public, alias: '_TSAFECALLRESULT1_FAIL'];
begin
  RawFail:=HRESULT($80004005);
end;

{ writes the slot, then fails }
function RawFailWrites(out ret: pointer): HRESULT; {$ifdef windows}stdcall{$else}cdecl{$endif}; [public, alias: '_TSAFECALLRESULT1_FAILW'];
begin
  MoveTarget(ret);
  RawFailWrites:=HRESULT($80004005);
end;

function RawPair(out ret: TPairRaw): HRESULT; {$ifdef windows}stdcall{$else}cdecl{$endif}; [public, alias: '_TSAFECALLRESULT1_PAIR'];
var
  tmp: AnsiString;
begin
  MoveTarget(ret.i);
  tmp:=Text;
  ret.s:=pointer(tmp);
  pointer(tmp):=nil;
  RawPair:=0;
end;

function GetIntf: IUnknown; safecall; external name '_TSAFECALLRESULT1_INTF';
function GetPair: TPair; safecall; external name '_TSAFECALLRESULT1_PAIR';
function GetIntfFlag(flag: longint): IUnknown; safecall; external name '_TSAFECALLRESULT1_FLAG';
function GetStr: AnsiString; safecall; external name '_TSAFECALLRESULT1_STR';
function GetFail: IUnknown; safecall; external name '_TSAFECALLRESULT1_FAIL';
function GetUStr: UnicodeString; safecall; external name '_TSAFECALLRESULT1_USTR';
function GetStatic: TIntfPair; safecall; external name '_TSAFECALLRESULT1_STATIC';
function GetFailWrites: IUnknown; safecall; external name '_TSAFECALLRESULT1_FAILW';

{ the method table of the hand-made objects }
function RawQueryInterface(self: pointer; constref iid: TGuid; out obj): longint; {$ifdef windows}stdcall{$else}cdecl{$endif};
begin
  pointer(obj):=nil;
  RawQueryInterface:=longint($80004002);
end;

function RawAddRef(self: pointer): longint; {$ifdef windows}stdcall{$else}cdecl{$endif};
begin
  RawAddRef:=1;
end;

function RawRelease(self: pointer): longint; {$ifdef windows}stdcall{$else}cdecl{$endif};
begin
  RawRelease:=1;
end;

function RawGet(self: pointer; out ret: pointer): HRESULT; {$ifdef windows}stdcall{$else}cdecl{$endif};
begin
  LastSource:=TRawObject(self^).index;
  MoveTarget(ret);
  RawGet:=0;
end;

const
  RawVmt: array[0..3] of pointer = (@RawQueryInterface, @RawAddRef, @RawRelease, @RawGet);

function TPascalSource.Get: IUnknown; safecall;
begin
  result:=TargetIntf;
end;

{ a Pascal safecall function that hands on what a callee in another language
  gives it }
function ForwardIntf: IUnknown; safecall;
begin
  ForwardIntf:=GetIntf;
end;

class operator TMopRec.Initialize(var r: TMopRec);
begin
  inc(MopInits);
  r.x:=0;
end;

class operator TMopRec.Finalize(var r: TMopRec);
begin
  inc(MopFinals);
end;

{ these fail before they assign their result }
function TMopSource.GetMop: TMopRec; safecall;
begin
  raise Exception.Create('fails');
end;

function TMopSource.GetMopArr: TMopArrRec; safecall;
begin
  raise Exception.Create('fails');
end;

function TMopSource.GetMopObj: TMopObj; safecall;
begin
  raise Exception.Create('fails');
end;

function TMopSource.GetMopStatic: TMopStatic; safecall;
begin
  raise Exception.Create('fails');
end;
procedure Check(got, want: longint; code: longint);
begin
  if got<>want then
    begin
      writeln('check ',code,': ',got,', expected ',want);
      halt(code);
    end;
end;

procedure IntoLocalTwice;
var
  d: IUnknown;
begin
  d:=GetIntf;
  d:=GetIntf;
  d:=nil;
end;

procedure IntoLocalHoldingOther;
var
  d: IUnknown;
begin
  d:=OtherIntf;
  d:=GetIntf;
  d:=nil;
end;

procedure UsedInExpressions;
var
  i: longint;
begin
  for i:=1 to 2 do
    if GetIntf=nil then
      halt(20);
end;

procedure IntoGlobal;
var
  i: longint;
begin
  for i:=1 to 2 do
    begin
      GlobalIntf:=GetIntf;
      GlobalIntf:=nil;
    end;
end;

procedure StrIntoLocalTwice;
var
  s: AnsiString;
begin
  s:=GetStr;
  s:=GetStr;
  s:='';
end;

procedure StrUsedInExpressions;
var
  i: longint;
begin
  for i:=1 to 2 do
    if length(GetStr)<>3 then
      halt(21);
end;

procedure InterfaceMethodTwice;
var
  d: IUnknown;
begin
  d:=Sources[0].Get;
  d:=Sources[0].Get;
  d:=nil;
end;

{ the destination's value, read while the call's arguments are evaluated }
procedure ArgumentReadsDestination;
var
  d: IUnknown;

  function SeesOther: longint;
  begin
    SeesOther:=ord(d=OtherIntf);
  end;

begin
  d:=OtherIntf;
  d:=GetIntfFlag(SeesOther);
  d:=nil;
end;

{ the destination's value, read while the call's receiver is evaluated }
procedure ReceiverReadsDestination;
var
  d: IUnknown;
begin
  d:=OtherIntf;
  d:=Sources[ord(d<>nil)].Get;
  d:=nil;
end;

{ a call that fails leaves the destination as it was }
function FailKeepsDestination: longint;
var
  d: IUnknown;
begin
  d:=OtherIntf;
  FailKeepsDestination:=0;
  try
    d:=GetFail;
  except
    on ESafecallException do
      FailKeepsDestination:=ord(d=OtherIntf);
  end;
  d:=nil;
end;

{ a record holding an interface is released as soon as the field is set to nil }
function PairReleasedAtOnce: longint;
var
  p: TPair;
  before: longint;
begin
  before:=Target.RefCount;
  p:=GetPair;
  p:=GetPair;
  p.i:=nil;
  PairReleasedAtOnce:=Target.RefCount-before;
  p.s:='';
end;

{ a Pascal safecall function's result handed on from such a callee }
procedure ForwardTwice;
var
  d: IUnknown;
begin
  d:=ForwardIntf;
  d:=ForwardIntf;
  d:=nil;
end;

function GetSelfRec: TSelfRec; safecall;
begin
  Result.Text:=Copy('self',1,4);
end;

{ the static field is not part of the value: a safecall result of the record's
  type compiles, and its text arrives once }
function SelfRecArrives: longint;
var
  r: TSelfRec;
begin
  r:=GetSelfRec;
  if r.Text<>'self' then
    exit(-1);
  result:=StringRefCount(r.Text);
end;

{ a record with management operators -- itself, in an array field, in an
  object's ancestor, in a static array -- from a call that fails: finalized
  as often as initialized }
procedure MopFails(which: longint);
var
  m: TMopRec;
  ma: TMopArrRec;
  mo: TMopObj;
  ms: TMopStatic;
  s: TMopSource;
begin
  s:=TMopSource.Create;
  try
    case which of
      0: m:=s.GetMop;
      1: ma:=s.GetMopArr;
      2: mo:=s.GetMopObj;
      3: ms:=s.GetMopStatic;
    end;
  except
    on ESafecallException do ;
  end;
  s.Free;
end;

procedure UStrIntoLocalTwice;
var
  s: UnicodeString;
begin
  s:=GetUStr;
  s:=GetUStr;
  s:='';
end;

procedure StaticIntoLocalTwice;
var
  p: TIntfPair;
begin
  p:=GetStatic;
  p:=GetStatic;
  p[0]:=nil;
  p[1]:=nil;
end;

{ a call that writes its result and then fails, twice: the destination stays
  as it was and nothing is kept from it; the count of such failures }
function FailAfterWriting: longint;
var
  d: IUnknown;
  i: longint;
begin
  d:=OtherIntf;
  FailAfterWriting:=0;
  for i:=1 to 2 do
    try
      d:=GetFailWrites;
    except
      on ESafecallException do
        if d=OtherIntf then
          inc(FailAfterWriting);
    end;
  d:=nil;
end;

procedure PairIntoLocalTwice;
var
  p: TPair;
begin
  p:=GetPair;
  p:=GetPair;
  p.s:='';
  p.i:=nil;
end;

procedure PascalCallee;
var
  i: longint;
  s: ISource;
  p: TPascalSource;
  d: IUnknown;
begin
  p:=TPascalSource.Create;
  s:=p;
  d:=OtherIntf;
  d:=s.Get;
  d:=s.Get;
  for i:=1 to 2 do
    if s.Get=nil then
      halt(22);
  d:=nil;
  s:=nil;
end;

var
  base, otherbase: longint;
begin
  Target:=TCounted.Create;
  TargetIntf:=Target;
  TargetKeep:=TargetIntf;
  Other:=TCounted.Create;
  OtherIntf:=Other;
  OtherKeep:=OtherIntf;
  Text:='abc';
  UniqueString(Text);
  TextKeep:=Text;
  UText:='abc';
  UniqueString(UText);
  UTextKeep:=UText;
  RawObjects[0].vmt:=@RawVmt;
  RawObjects[0].index:=0;
  RawObjects[1].vmt:=@RawVmt;
  RawObjects[1].index:=1;
  pointer(Sources[0]):=@RawObjects[0];
  pointer(Sources[1]):=@RawObjects[1];

  base:=Target.RefCount;
  IntoLocalTwice;
  Check(Target.RefCount,base,1);
  base:=Target.RefCount;
  otherbase:=Other.RefCount;
  IntoLocalHoldingOther;
  Check(Target.RefCount,base,2);
  Check(Other.RefCount,otherbase,3);
  base:=Target.RefCount;
  UsedInExpressions;
  Check(Target.RefCount,base,4);
  base:=Target.RefCount;
  IntoGlobal;
  Check(Target.RefCount,base,5);
  base:=StringRefCount(Text);
  StrIntoLocalTwice;
  Check(StringRefCount(Text),base,6);
  base:=StringRefCount(Text);
  StrUsedInExpressions;
  Check(StringRefCount(Text),base,7);
  base:=Target.RefCount;
  InterfaceMethodTwice;
  Check(Target.RefCount,base,8);
  LastFlag:=-1;
  otherbase:=Other.RefCount;
  ArgumentReadsDestination;
  Check(LastFlag,1,9);
  { the destination, which a nested routine reads, gave its old value back }
  Check(Other.RefCount,otherbase,24);
  LastSource:=-1;
  ReceiverReadsDestination;
  Check(LastSource,1,10);
  Check(FailKeepsDestination,1,11);
  base:=Target.RefCount;
  otherbase:=Other.RefCount;
  PascalCallee;
  Check(Target.RefCount,base,12);
  Check(Other.RefCount,otherbase,13);
  base:=Target.RefCount;
  otherbase:=StringRefCount(Text);
  PairIntoLocalTwice;
  Check(Target.RefCount,base,15);
  Check(StringRefCount(Text),otherbase,16);
  MopInits:=0;
  MopFinals:=0;
  MopFails(0);
  Check(MopFinals,MopInits,17);
  MopInits:=0;
  MopFinals:=0;
  MopFails(1);
  Check(MopFinals,MopInits,19);
  MopInits:=0;
  MopFinals:=0;
  MopFails(2);
  Check(MopFinals,MopInits,23);
  base:=StringRefCount(UText);
  UStrIntoLocalTwice;
  Check(StringRefCount(UText),base,25);
  base:=Target.RefCount;
  StaticIntoLocalTwice;
  Check(Target.RefCount,base,27);
  base:=Target.RefCount;
  otherbase:=Other.RefCount;
  Check(FailAfterWriting,2,32);
  Check(Target.RefCount,base,28);
  Check(Other.RefCount,otherbase,29);
  Check(PairReleasedAtOnce,0,31);
  MopInits:=0;
  MopFinals:=0;
  MopFails(3);
  Check(MopFinals,MopInits,33);
  base:=Target.RefCount;
  ForwardTwice;
  Check(Target.RefCount,base,36);
  Check(SelfRecArrives,1,37);
  { the hand-made objects are not counted }
  pointer(Sources[0]):=nil;
  pointer(Sources[1]):=nil;
  writeln('ok');
end.
