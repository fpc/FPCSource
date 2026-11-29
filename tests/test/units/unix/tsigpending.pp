{ %target=linux,darwin,freebsd,netbsd,openbsd,dragonfly }
{ FpSigPending reports a blocked signal as pending until it is unblocked and delivered }
program tsigpending;

{$mode objfpc}{$h+}

uses
  BaseUnix;

var
  lDelivered: Boolean;


// Record the delivery of SIGUSR1
procedure Handler(aSig: cint); cdecl;

begin
  lDelivered:=True;
end;


// Halt with aCode and write aMsg when aOk is false
procedure Check(aCode: Integer; aOk: Boolean; const aMsg: string);

begin
  if not aOk then
    begin
    writeln('check ',aCode,' failed: ',aMsg);
    halt(aCode);
    end;
end;


// True when FpSigPending succeeds and reports SIGUSR1; aCode identifies the check of the result
function Usr1Pending(aCode: Integer): Boolean;

var
  lPending: TSigSet;

begin
  fpSigEmptySet(lPending);
  Check(aCode,FpSigPending(lPending)=0,'FpSigPending result');
  Result:=fpSigIsMember(lPending,SIGUSR1)=1;
end;


var
  lSet, lOld: TSigSet;

begin
  Check(1,fpSignal(SIGUSR1,SignalHandler(@Handler))<>SignalHandler(SIG_ERR),'install handler');
  Check(3,not Usr1Pending(2),'SIGUSR1 not pending at the start');

  fpSigEmptySet(lSet);
  fpSigAddSet(lSet,SIGUSR1);
  Check(4,FpSigProcMask(SIG_BLOCK,@lSet,@lOld)=0,'block SIGUSR1');
  Check(5,FpKill(FpGetPid,SIGUSR1)=0,'kill self');
  Check(7,Usr1Pending(6),'blocked SIGUSR1 pending');
  Check(8,not lDelivered,'blocked SIGUSR1 not delivered');

  Check(9,FpSigProcMask(SIG_SETMASK,@lOld,nil)=0,'unblock SIGUSR1');
  Check(10,lDelivered,'SIGUSR1 delivered after unblocking');
  Check(12,not Usr1Pending(11),'SIGUSR1 no longer pending');
  writeln('ok');
end.
