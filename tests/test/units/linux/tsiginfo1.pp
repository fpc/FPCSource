{ %target=linux }
{ tsiginfo has the size and layout of siginfo_t of the kernel: 128 bytes,
  _sifields at offset 16 on 64 bit targets, _sigpoll._band is a long; the
  fields of a SIGPOLL style signal (F_SETSIG) are read with fpSigTimedWait }
program tsiginfo1;

{$mode objfpc}{$h+}

uses
  BaseUnix;

const
  { asm-generic/fcntl.h }
  F_SETSIG = 10;
{$if defined(cpumips)}
  O_ASYNC_ = $1000;
{$elseif defined(cpusparc) or defined(cpusparc64)}
  O_ASYNC_ = $40;
{$else}
  O_ASYNC_ = $2000;
{$endif}
  POLLRDNORM_ = $40;

var
  lPipe: TFilDes;
  lSet: TSigSet;
  lInfo: TSigInfo;
  lTimeOut: TTimeSpec;
  lRes: cint;
  lByte: Byte;
  lSifields, lFdOfs: PtrUInt;


// Halt with aCode and write aMsg when aOk is false
procedure Check(aCode: Integer; aOk: Boolean; const aMsg: string);

begin
  if not aOk then
    begin
    writeln('check ',aCode,' failed: ',aMsg);
    halt(aCode);
    end;
end;


function IntStr(aValue: Int64): string;

begin
  str(aValue,Result);
end;


begin
  { layout }
  lSifields:=PtrUInt(@TSigInfo(nil^)._sifields);
  lFdOfs:=PtrUInt(@TSigInfo(nil^)._sifields._sigpoll._fd)-lSifields;
  Check(1,SizeOf(TSigInfo)=128,'SizeOf(TSigInfo) is '+IntStr(SizeOf(TSigInfo))+', expected 128');
{$ifdef cpu64}
  Check(2,lSifields=16,'offset of _sifields is '+IntStr(lSifields)+', expected 16');
{$else}
  Check(2,lSifields=12,'offset of _sifields is '+IntStr(lSifields)+', expected 12');
{$endif}
{$ifdef cpusparc64}
  Check(3,lFdOfs=4,'offset of _sigpoll._fd in _sifields is '+IntStr(lFdOfs)+', expected 4');
{$else}
  Check(3,lFdOfs=SizeOf(clong),'offset of _sigpoll._fd in _sifields is '+IntStr(lFdOfs)+', expected '+IntStr(SizeOf(clong)));
{$endif}

  { SIGUSR1 with the fields of SIGPOLL when data arrives in the pipe }
  fpSigEmptySet(lSet);
  fpSigAddSet(lSet,SIGUSR1);
  Check(4,FpSigProcMask(SIG_BLOCK,@lSet,nil)=0,'block SIGUSR1');
  Check(5,fpPipe(lPipe)=0,'fpPipe failed');
  Check(6,fpFcntl(lPipe[0],F_SetOwn,fpGetPid)=0,'F_SetOwn failed');
  Check(7,fpFcntl(lPipe[0],F_SETSIG,SIGUSR1)=0,'F_SETSIG failed');
  Check(8,fpFcntl(lPipe[0],F_SetFl,fpFcntl(lPipe[0],F_GetFl) or O_ASYNC_)=0,'O_ASYNC failed');
  lByte:=1;
  Check(9,fpWrite(lPipe[1],lByte,1)=1,'fpWrite failed');

  FillChar(lInfo,SizeOf(lInfo),$ff);
  lTimeOut.tv_sec:=5;
  lTimeOut.tv_nsec:=0;
  lRes:=fpSigTimedWait(lSet,@lInfo,@lTimeOut);
  Check(10,lRes=SIGUSR1,'fpSigTimedWait returned '+IntStr(lRes)+', errno '+IntStr(fpGetErrno));
  Check(11,lInfo.si_signo=SIGUSR1,'si_signo is '+IntStr(lInfo.si_signo));
  Check(12,lInfo.si_code=POLL_IN,'si_code is '+IntStr(lInfo.si_code)+', expected POLL_IN');
  Check(13,lInfo._sifields._sigpoll._fd=lPipe[0],'_sigpoll._fd is '+IntStr(lInfo._sifields._sigpoll._fd)+', expected '+IntStr(lPipe[0]));
  Check(14,lInfo._sifields._sigpoll._band=(POLLIN or POLLRDNORM_),'_sigpoll._band is '+IntStr(lInfo._sifields._sigpoll._band)+', expected '+IntStr(POLLIN or POLLRDNORM_));

  fpClose(lPipe[0]);
  fpClose(lPipe[1]);
  writeln('ok');
end.
