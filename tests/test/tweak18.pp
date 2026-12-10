{ %skiptarget=amiga,amstradcpc,aros,atari,beos,embedded,emx,freertos,gba,go32v2,haiku,human68k,java,macosclassic,morphos,msdos,msxdos,nds,netware,netwlibc,os2,palmos,ps1,sinclairql,symbian,watcom,wdosx,wii,win16,zxspectrum }
{ An interface field of an old-style object with System.WeakAttribute is not
  reference counted and reads nil once its object is destroyed: in an object
  on the stack, in a copy of it, in one allocated with New and a constructor,
  and in one nested in a record. }
program tweak18;

{$mode objfpc}{$H+}
{$modeswitch prefixedattributes}

type
  IPing = interface
    ['{A1D4F6B2-3C5E-4A79-8B0D-1E2F3A4B5C6D}']
    function Ping: LongInt;
  end;

  TPing = class(TInterfacedObject, IPing)
    function Ping: LongInt;
  end;

  TPlainObj = object
    [Weak] Faint: IPing;
    Strong: IPing;
    function Pinged: LongInt;
  end;

  PVirtObj = ^TVirtObj;
  TVirtObj = object
    [Weak] Faint: IPing;
    constructor Init(const aPing: IPing);
    destructor Done; virtual;
  end;

  TOuter = record
    Inner: TPlainObj;
  end;

var
  gErrors: LongInt = 0;

function TPing.Ping: LongInt;
begin
  Result := 7;
end;

function TPlainObj.Pinged: LongInt;
begin
  if Assigned(Faint) then
    Result := Faint.Ping
  else
    Result := 0;
end;

constructor TVirtObj.Init(const aPing: IPing);
begin
  Faint := aPing;
end;

destructor TVirtObj.Done;
begin
end;

procedure Check(aRow: LongInt; aOk: Boolean);
begin
  if not aOk then
  begin
    Writeln('row ', aRow, ' failed');
    Inc(gErrors);
  end;
end;

function RefCount(const aPing: IPing): LongInt;
begin
  Result := (aPing as TPing).RefCount;
end;

procedure OnStack;
var
  lObj, lCopy: TPlainObj;
  lStrong: IPing;
begin
  lStrong := TPing.Create;
  lObj.Faint := lStrong;
  Check(1, RefCount(lStrong) = 1);
  Check(2, lObj.Pinged = 7);
  lCopy := lObj;
  Check(3, (RefCount(lStrong) = 1) and (lCopy.Faint = lStrong));
  lObj.Strong := lObj.Faint;
  Check(4, RefCount(lStrong) = 2);
  lObj.Strong := nil;
  lStrong := nil;
  Check(5, (lObj.Faint = nil) and (lCopy.Faint = nil) and (lCopy.Pinged = 0));
end;

procedure OnHeap;
var
  lObj: PVirtObj;
  lStrong: IPing;
begin
  lStrong := TPing.Create;
  New(lObj, Init(lStrong));
  Check(10, (RefCount(lStrong) = 1) and (lObj^.Faint.Ping = 7));
  lStrong := nil;
  Check(11, lObj^.Faint = nil);
  lStrong := TPing.Create;
  lObj^.Faint := lStrong;
  Dispose(lObj, Done);
  Check(12, RefCount(lStrong) = 1);
  lStrong := nil;
end;

procedure Nested;
var
  lOuter, lCopy: TOuter;
  lStrong: IPing;
begin
  lStrong := TPing.Create;
  lOuter.Inner.Faint := lStrong;
  lCopy := lOuter;
  Check(20, (RefCount(lStrong) = 1) and (lCopy.Inner.Pinged = 7));
  lStrong := nil;
  Check(21, (lOuter.Inner.Faint = nil) and (lCopy.Inner.Faint = nil));
end;

begin
  Check(30, HasWeakRef(TPlainObj) and HasWeakRef(TVirtObj) and HasWeakRef(TOuter));
  OnStack;
  OnHeap;
  Nested;
  if gErrors <> 0 then
    Halt(1);
  Writeln('ok');
end.
