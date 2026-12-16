{ %skiptarget=amiga,amstradcpc,aros,atari,beos,embedded,emx,freertos,gba,go32v2,haiku,human68k,java,macosclassic,morphos,msdos,msxdos,nds,netware,netwlibc,os2,palmos,ps1,sinclairql,symbian,watcom,wdosx,wii,win16,zxspectrum }
{ A reference with System.WeakAttribute stored while its object is cleaned
  up reads nil once the object is destroyed, as one stored before does: while
  its fields are finalized (here by a record's Finalize operator in a field of
  the object), also when it is the first weak reference the program
  registers, and while its monitor data is released (by a monitor manager's
  DoFreeMonitorData). }
program tweak16;

{$mode delphi}
{$modeswitch prefixedattributes}
{$modeswitch advancedrecords}

type
  THolder = class
  public
    [Weak] Faint: IInterface;
  end;

  TCleanup = record
    Token: Byte;
    class operator Finalize(var aRec: TCleanup);
  end;

  TOwner = class(TNoRefCountObject)
  public
    Cleanup: TCleanup;
  end;

var
  gHolder: THolder;
  gOwner: TOwner;
  gEarly: THolder;

class operator TCleanup.Finalize(var aRec: TCleanup);
begin
  if Assigned(gOwner) then
    gHolder.Faint := gOwner;
end;

procedure Check(aOk: Boolean; aCode: LongInt; const aWhat: string);
begin
  if not aOk then
    begin
      Writeln('failed: ', aWhat);
      Halt(aCode);
    end;
end;

{$if declared(SetMonitorManager)}
var
  gOldMonitor, gNewMonitor: TMonitorManager;
  gPlain: TNoRefCountObject;
  gMonitorData: LongInt;
  gMonitorFreed: LongInt;

{ the manager's own monitor data is a marker, which it releases by storing a
  weak reference to the object being destroyed }
procedure FreeMonitorDataStoring(aData: Pointer);
begin
  if aData = @gMonitorData then
    Inc(gMonitorFreed);
  if Assigned(gPlain) then
    gHolder.Faint := gPlain;
end;

procedure CheckMonitorRelease;
begin
  gOldMonitor := GetMonitorManager;
  gNewMonitor := gOldMonitor;
  gNewMonitor.DoFreeMonitorData := @FreeMonitorDataStoring;
  SetMonitorManager(gNewMonitor);
  gPlain := TNoRefCountObject.Create;
  gNewMonitor.DoSetMonitorObjectData(gPlain, @gMonitorData, nil);
  gPlain.Free;
  SetMonitorManager(gOldMonitor);
  Check(gMonitorFreed = 1, 4, 'the monitor data is released once');
  Check(Pointer(gHolder.Faint) = nil, 5, 'a weak reference stored while the monitor data is released reads nil');
  gPlain := nil;
end;
{$endif}

begin
  gHolder := THolder.Create;
  gEarly := THolder.Create;

  { no weak reference registered before: the one stored during the
    finalization of the fields is the first }
  gOwner := TOwner.Create;
  gOwner.Free;
  Check(Pointer(gHolder.Faint) = nil, 1, 'a first weak reference stored while the fields are finalized reads nil');

  { another weak reference to the object exists before it is destroyed }
  gOwner := TOwner.Create;
  gEarly.Faint := gOwner;
  gOwner.Free;
  Check(Pointer(gEarly.Faint) = nil, 2, 'a weak reference stored before reads nil');
  Check(Pointer(gHolder.Faint) = nil, 3, 'a weak reference stored while the fields are finalized reads nil');
  gOwner := nil;

{$if declared(SetMonitorManager)}
  CheckMonitorRelease;
{$endif}

  gEarly.Free;
  gHolder.Free;
  Writeln('ok');
end.
