{ %skiptarget=amiga,amstradcpc,aros,atari,beos,embedded,emx,freertos,gba,go32v2,haiku,human68k,java,macosclassic,morphos,msdos,msxdos,nds,netware,netwlibc,os2,palmos,ps1,sinclairql,symbian,watcom,wdosx,wii,win16,zxspectrum }
{ A field or a variable with System.WeakAttribute, read as a value, is the
  interface it names, or nil once its object is destroyed, and behaves as any
  other interface value: a method called through it, a strong variable
  assigned from it (which counts), a comparison and Assigned, a const and a
  value parameter, a function result, as, Supports, with, an explicit
  conversion, a property, and a capture by an anonymous function. Its address
  is that of the pointer to its control block. }
program tweak19;

{$mode delphi}
{$modeswitch prefixedattributes}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences}

uses
  SysUtils;

type
  IPing = interface
    ['{5F1C2A3B-4D6E-4F70-8192-A3B4C5D6E7F8}']
    function Ping: LongInt;
  end;

  IPong = interface
    ['{6A2B3C4D-5E6F-4071-8293-B4C5D6E7F809}']
    function Pong: LongInt;
  end;

  TObj = class(TInterfacedObject, IPing, IPong)
    function Ping: LongInt;
    function Pong: LongInt;
  end;

  THolder = class
  private
    [Weak] FFaint: IPing;
  public
    [Weak] Faint: IPing;
    property Prop: IPing read FFaint write FFaint;
    function Get: IPing;
  end;

  TGetPing = reference to function: IPing;

var
  gErrors: LongInt = 0;

function TObj.Ping: LongInt;
begin
  Result := 1;
end;

function TObj.Pong: LongInt;
begin
  Result := 2;
end;

function THolder.Get: IPing;
begin
  Result := Faint;
end;

procedure Check(aRow: LongInt; aOk: Boolean);
begin
  if not aOk then
  begin
    Writeln('row ', aRow, ' failed');
    Inc(gErrors);
  end;
end;

function ByConst(const aRef: IPing): LongInt;
begin
  if Assigned(aRef) then
    Result := aRef.Ping
  else
    Result := -1;
end;

function ByValue(aRef: IPing): LongInt;
begin
  if Assigned(aRef) then
    Result := (aRef as TObj).RefCount
  else
    Result := -1;
end;

function PongOf(const aRef: IPing): LongInt;
var
  lPong: IPong;
begin
  if Supports(aRef, IPong, lPong) then
    Result := lPong.Pong
  else
    Result := -1;
end;

{ each read below in its own routine, so that no temporary outlives it }

function CountAfterStrongCopy(aHolder: THolder; aObj: TObj): LongInt;
var
  lStrong: IPing;
begin
  lStrong := aHolder.Faint;
  Result := aObj.RefCount;
end;

function PongThroughAs(aHolder: THolder): LongInt;
begin
  Result := (aHolder.Faint as IPong).Pong;
end;

function SupportsPong(aHolder: THolder): Boolean;
begin
  Result := Supports(aHolder.Faint, IPong);
end;

function PingThroughWith(aHolder: THolder): LongInt;
begin
  with aHolder.Faint do
    Result := Ping;
end;

function SameAs(aHolder: THolder; aObj: TObj): Boolean;
var
  lRef: IPing;
begin
  lRef := aObj;
  Result := (aHolder.Faint = lRef) and (aHolder.Faint <> nil) and Assigned(aHolder.Faint);
end;

function RawEquals(aHolder: THolder; aObj: TObj): Boolean;
var
  lRef: IPing;
begin
  lRef := aObj;
  Result := Pointer(aHolder.Faint) = Pointer(lRef);
end;

function GetterPing(aHolder: THolder): LongInt;
begin
  Result := ByConst(aHolder.Get);
end;

function ClosurePing(aHolder: THolder): LongInt;
var
  lGet: TGetPing;
begin
  lGet := function: IPing begin Result := aHolder.Faint; end;
  Result := ByConst(lGet());
end;

function LocalRead(aObj: TObj): LongInt;
var
  [Weak] lFaint: IPing;
  lRef: IPing;
begin
  lRef := aObj;
  lFaint := lRef;
  lRef := nil;
  Result := ByConst(lFaint) + 10 * ByValue(lFaint);
end;

procedure Run;
var
  lObj: TObj;
  lHolder: THolder;
  lSlot: Pointer;
begin
  lObj := TObj.Create;
  lObj._AddRef;
  lHolder := THolder.Create;
  lHolder.Faint := lObj;
  lHolder.Prop := lObj;
  Check(1, lObj.RefCount = 1);
  Check(2, lHolder.Faint.Ping = 1);
  Check(3, CountAfterStrongCopy(lHolder, lObj) = 2);
  Check(4, lObj.RefCount = 1);
  Check(5, SameAs(lHolder, lObj));
  Check(6, RawEquals(lHolder, lObj));
  Check(7, ByConst(lHolder.Faint) = 1);
  Check(8, ByValue(lHolder.Faint) = 2);
  Check(9, PongThroughAs(lHolder) = 2);
  Check(10, SupportsPong(lHolder));
  Check(11, PongOf(lHolder.Faint) = 2);
  Check(12, PingThroughWith(lHolder) = 1);
  Check(13, GetterPing(lHolder) = 1);
  Check(14, ByConst(lHolder.Prop) = 1);
  Check(15, LocalRead(lObj) = 21);
  Check(16, ClosurePing(lHolder) = 1);
  Check(17, lObj.RefCount = 1);
  { the address is that of the control block pointer }
  lSlot := PPointer(@lHolder.Faint)^;
  Check(18, Assigned(lSlot) and (lSlot <> Pointer(lHolder.Faint)));
  lObj._Release;
  Check(19, PPointer(@lHolder.Faint)^ = lSlot);
  Check(20, (lHolder.Faint = nil) and not Assigned(lHolder.Faint) and (Pointer(lHolder.Faint) = nil));
  Check(21, ByConst(lHolder.Faint) = -1);
  Check(22, ByValue(lHolder.Faint) = -1);
  Check(23, PongOf(lHolder.Faint) = -1);
  Check(24, not SupportsPong(lHolder));
  Check(25, (GetterPing(lHolder) = -1) and (lHolder.Prop = nil));
  Check(26, ClosurePing(lHolder) = -1);
  lHolder.Free;
end;

begin
  Run;
  if gErrors <> 0 then
    Halt(1);
  Writeln('ok');
end.
