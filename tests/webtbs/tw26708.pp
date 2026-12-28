{ %target=linux,win32 }
{ %opt=-gh -gc }

{ Pointer checks accept threadvars and blocks allocated by another thread }
program tw26708;

{$mode objfpc}

uses
  {$ifdef unix}cthreads,{$endif}
  classes;

type
  TTestThread = class(TThread)
  protected
    procedure Execute; override;
  public
    Value: longint;
  end;

threadvar
  gRec: record
    First, Last: longint;
  end;

procedure CheckThreadvar(aValue: longint);

var
  lPointer: plongint;

begin
  lPointer:=@gRec.First;
  lPointer^:=aValue;
  lPointer:=@gRec.Last;
  lPointer^:=aValue+1;
  if (gRec.First<>aValue) or (gRec.Last<>aValue+1) then
    halt(1);
end;


procedure TTestThread.Execute;

begin
  CheckThreadvar(10);
  writeln('in thread');
  while not Terminated do
    Value:=42;
end;


var
  lThread: TTestThread;

begin
  HaltOnNotReleased:=true;
  CheckThreadvar(1);
  writeln('in main');
  lThread:=TTestThread.Create(false);
  while lThread.Value<>42 do
    ThreadSwitch;
  lThread.Terminate;
  lThread.WaitFor;
  lThread.Free;
  if (gRec.First<>1) or (gRec.Last<>2) then
    halt(2);
end.
