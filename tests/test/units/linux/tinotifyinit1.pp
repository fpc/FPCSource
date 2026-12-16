{ %target=linux }
{ inotify_init1 passes IN_NONBLOCK and IN_CLOEXEC to the kernel }

program tinotifyinit1;

{$mode objfpc}

uses
  ctypes, baseunix, linux;

const
  cCloseOnExec = 1;

var
  gFailures: Integer;


// Reports a failed check
procedure Check(aOK: Boolean; const aMessage: string);

begin
  if not aOK then
    begin
    Writeln('FAIL ', aMessage);
    Inc(gFailures);
    end;
end;


// Checks the descriptor flags of inotify_init1(aFlags)
procedure CheckFlags(aFlags: cint; const aName: string);

var
  lFd: cint;
begin
  lFd:=inotify_init1(aFlags);
  Check(lFd>=0, aName+': inotify_init1 returns a descriptor');
  if lFd<0 then
    Exit;
  Check(((fpFcntl(lFd, F_GETFL) and O_NONBLOCK)<>0)=((aFlags and IN_NONBLOCK)<>0),
    aName+': O_NONBLOCK is set exactly when IN_NONBLOCK is passed');
  Check(((fpFcntl(lFd, F_GETFD) and cCloseOnExec)<>0)=((aFlags and IN_CLOEXEC)<>0),
    aName+': FD_CLOEXEC is set exactly when IN_CLOEXEC is passed');
  fpClose(lFd);
end;


procedure OnAlarm(aSignal: cint); cdecl;

begin
end;


// A read on a non-blocking inotify descriptor without events fails at once with EAGAIN
procedure CheckNonBlockingRead;

var
  lFd, lRead, lError: cint;
  lAction: SigActionRec;
  lBuf: array[0..1023] of Byte;
begin
  lFd:=inotify_init1(IN_NONBLOCK);
  Check(lFd>=0, 'inotify_init1(IN_NONBLOCK) returns a descriptor');
  if lFd<0 then
    Exit;
  FillChar(lAction, SizeOf(lAction), 0);
  lAction.sa_handler:=SigActionHandler(@OnAlarm);
  fpSigAction(SIGALRM, @lAction, nil);
  fpAlarm(2);
  lRead:=fpRead(lFd, lBuf, SizeOf(lBuf));
  lError:=fpgeterrno;
  fpAlarm(0);
  Check((lRead<0) and (lError=ESysEAGAIN), 'a read without events fails at once with EAGAIN');
  fpClose(lFd);
end;


begin
  CheckFlags(0, '0');
  CheckFlags(IN_NONBLOCK, 'IN_NONBLOCK');
  CheckFlags(IN_CLOEXEC, 'IN_CLOEXEC');
  CheckFlags(IN_NONBLOCK or IN_CLOEXEC, 'IN_NONBLOCK or IN_CLOEXEC');
  CheckNonBlockingRead;
  if gFailures>0 then
    begin
    Writeln(gFailures, ' check(s) failed');
    Halt(1);
    end;
  Writeln('ok');
end.
