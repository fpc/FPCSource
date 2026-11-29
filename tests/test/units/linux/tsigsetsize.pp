{ %target=linux }
{ FpSigTimedWait, FpSigSuspend and epoll_pwait with a signal mask pass the kernel sigset_t size }
program tsigsetsize;

{$mode objfpc}{$h+}

uses
  BaseUnix, Linux;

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
    writeln('check ',aCode,' failed: ',aMsg,' (errno ',fpgeterrno,')');
    halt(aCode);
    end;
end;


var
  lSet, lOld, lEmpty: TSigSet;
  lZero: TTimeSpec;
  lRes: cint;
  lEp: cint;
  lEvent: epoll_event;

begin
  Check(1,fpSignal(SIGUSR1,SignalHandler(@Handler))<>SignalHandler(SIG_ERR),'install handler');
  fpSigEmptySet(lSet);
  fpSigAddSet(lSet,SIGUSR1);
  fpSigEmptySet(lEmpty);
  Check(2,FpSigProcMask(SIG_BLOCK,@lSet,@lOld)=0,'block SIGUSR1');

  Check(3,FpKill(FpGetPid,SIGUSR1)=0,'kill self');
  lZero.tv_sec:=0;
  lZero.tv_nsec:=0;
  lRes:=FpSigTimedWait(lSet,nil,@lZero);
  Check(4,lRes=SIGUSR1,'FpSigTimedWait returns the pending SIGUSR1');
  Check(5,not lDelivered,'SIGUSR1 taken by FpSigTimedWait is not delivered');

  Check(6,FpKill(FpGetPid,SIGUSR1)=0,'kill self');
  lRes:=FpSigSuspend(lEmpty);
  Check(7,(lRes=-1) and (fpgeterrno=ESysEINTR),'FpSigSuspend returns -1 with EINTR');
  Check(8,lDelivered,'FpSigSuspend delivers the pending SIGUSR1');

  lEp:=epoll_create(1);
  Check(9,lEp>=0,'epoll_create');
  Check(10,epoll_pwait(lEp,@lEvent,1,0,@lEmpty)=0,'epoll_pwait with a signal mask');
  Check(11,epoll_pwait(lEp,@lEvent,1,0,nil)=0,'epoll_pwait without a signal mask');
  Check(12,epoll_wait(lEp,@lEvent,1,0)=0,'epoll_wait');
  fpClose(lEp);

  Check(13,FpSigProcMask(SIG_SETMASK,@lOld,nil)=0,'restore the signal mask');
  writeln('ok');
end.
