{ %target=linux,freebsd,darwin,win32,win64 }
{ The monitor of an object and the weak references to it share its hidden
  monitor slot: entering and leaving the monitor works before and after a
  weak reference names the object, and the reference reads nil once the
  object is destroyed. }
program tweak20;

{$mode delphi}
{$modeswitch prefixedattributes}

uses
{$ifdef unix}
  cthreads,
{$endif}
  SysUtils, fpmonitor;

type
  THolder = class
  public
    [Weak] Faint: IInterface;
  end;

var
  gErrors: LongInt = 0;

procedure Check(aRow: LongInt; aOk: Boolean);
begin
  if not aOk then
  begin
    Writeln('row ', aRow, ' failed');
    Inc(gErrors);
  end;
end;

procedure Run(aMonitorFirst: Boolean; aRowBase: LongInt);
var
  lObj: TInterfacedObject;
  lStrong: IInterface;
  lHolder: THolder;
begin
  lObj := TInterfacedObject.Create;
  lStrong := lObj;
  lHolder := THolder.Create;
  if aMonitorFirst then
  begin
    TMonitor.Enter(lObj);
    TMonitor.Exit(lObj);
  end;
  lHolder.Faint := lStrong;
  Check(aRowBase + 1, TMonitor.TryEnter(lObj));
  TMonitor.Exit(lObj);
  TMonitor.Enter(lObj);
  Check(aRowBase + 2, lHolder.Faint = lStrong);
  TMonitor.Exit(lObj);
  Check(aRowBase + 3, lObj.RefCount = 1);
  lStrong := nil;
  Check(aRowBase + 4, lHolder.Faint = nil);
  lHolder.Free;
end;

begin
  Run(True, 0);
  Run(False, 10);
  if gErrors <> 0 then
    Halt(1);
  Writeln('ok');
end.
