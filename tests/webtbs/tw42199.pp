{ %TARGET=linux }
{ %SKIPCPU=aarch64,loongarch64,riscv32 }
{ a syscall result below -4095 is a success, issue #42199 }
program tw42199;

{$mode objfpc}{$h+}

uses
  BaseUnix;

const
  F_SETOWN = 8;
  F_GETOWN = 9;
  ErrnoSentinel = 1234;


// Halts with aCode when aCondition does not hold
procedure Check(aCode: Integer; aCondition: Boolean; const aMsg: string);

begin
  if not aCondition then
    begin
    writeln('Failed: ',aMsg);
    halt(aCode);
    end;
end;


var
  lFds: TFilDes;
  lPgrp: TPid;
  lRes: cint;

begin
  lPgrp:=FpGetpgrp;
  if lPgrp<=4095 then
    begin
    writeln('ok (process group id ',lPgrp,' too small to test)');
    exit;
    end;
  Check(1,FpPipe(lFds)=0,'pipe');
  Check(2,FpFcntl(lFds[0],F_SETOWN,-lPgrp)=0,'F_SETOWN');
  FpSetErrno(ErrnoSentinel);
  lRes:=FpFcntl(lFds[0],F_GETOWN);
  Check(3,lRes=-lPgrp,'F_GETOWN returns the negative process group id');
  Check(4,FpGetErrno=ErrnoSentinel,'F_GETOWN leaves errno unchanged');
  FpSetErrno(ErrnoSentinel);
  lRes:=FpFcntl(-1,F_GETOWN);
  Check(5,lRes=-1,'F_GETOWN on fd -1 returns -1');
  Check(6,FpGetErrno=ESysEBADF,'F_GETOWN on fd -1 sets errno to EBADF');
  FpClose(lFds[0]);
  FpClose(lFds[1]);
  writeln('ok');
end.
