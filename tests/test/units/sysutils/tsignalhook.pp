{ %target=linux,freebsd,netbsd,openbsd,dragonfly,darwin,solaris,haiku,aix,android }
{ %skipcpu=jvm }
{ InquireSignal, UnhookSignal and AbandonSignalHandler for the signals that are
  not hooked when a program starts, RTL_SIGQUIT among them }
program tsignalhook;

{$mode objfpc}{$h+}

uses
  BaseUnix, SysUtils;

var
  Failures: Integer = 0;


procedure Check(const aName: string; aRtlSig: Integer; aExpected: TSignalState);

var
  lState: TSignalState;

begin
  lState:=InquireSignal(aRtlSig);
  if lState=aExpected then
    exit;
  writeln(aRtlSig,', ',aName,': ',lState,', expected ',aExpected);
  Inc(Failures);
end;


{ is the default action of the system in place? }
function IsDefault(aSig: cint): boolean;

var
  lAct: SigActionRec;

begin
  fpsigaction(aSig,nil,@lAct);
  Result:=pointer(lAct.sa_handler)=pointer(SIG_DFL);
end;


procedure CheckDefault(const aName: string; aRtlSig: Integer; aSig: cint; aExpected: boolean);

begin
  if IsDefault(aSig)=aExpected then
    exit;
  writeln(aRtlSig,', ',aName,': default action ',not aExpected);
  Inc(Failures);
end;


procedure TestSignal(aRtlSig: Integer; aSig: cint);

begin
  { a shell can start a program with these signals ignored }
  fpsignal(aSig,SignalHandler(SIG_DFL));
  Check('at the start',aRtlSig,ssNotHooked);
  HookSignal(aRtlSig);
  Check('after HookSignal',aRtlSig,ssHooked);
  UnhookSignal(aRtlSig);
  Check('after UnhookSignal',aRtlSig,ssNotHooked);
  CheckDefault('after UnhookSignal',aRtlSig,aSig,true);
  HookSignal(aRtlSig);
  AbandonSignalHandler(aRtlSig);
  Check('after AbandonSignalHandler',aRtlSig,ssNotHooked);
  UnhookSignal(aRtlSig);
  CheckDefault('after AbandonSignalHandler and UnhookSignal',aRtlSig,aSig,false);
  fpsignal(aSig,SignalHandler(SIG_DFL));
end;


begin
  TestSignal(RTL_SIGINT,SIGINT);
  TestSignal(RTL_SIGQUIT,SIGQUIT);
  if Failures<>0 then
    halt(1);
  writeln('ok');
end.
