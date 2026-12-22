{ %TARGET=linux }
{ %CPU=riscv32,riscv64,loongarch64,aarch64 }
{ the signals in sa_mask are blocked while the handler runs }
program tsigactionmask;

{$mode objfpc}{$h+}

uses
  BaseUnix;

var
  Order: ShortString;


procedure HandleUsr1(aSignal: LongInt; aInfo: PSigInfo; aContext: PSigContext); cdecl;
begin
  Order:=Order+'1';
  { stays pending until this handler has returned }
  FpKill(FpGetPid,SIGUSR2);
  Order:=Order+'a';
end;


procedure HandleUsr2(aSignal: LongInt; aInfo: PSigInfo; aContext: PSigContext); cdecl;
begin
  Order:=Order+'2';
end;


var
  lAction, lOld: SigActionRec;
  lBoth: TSigSet;
begin
  { the program that started this one may have blocked them }
  FpSigEmptySet(lBoth);
  FpSigAddSet(lBoth,SIGUSR1);
  FpSigAddSet(lBoth,SIGUSR2);
  FpSigProcMask(SIG_UNBLOCK,@lBoth,nil);
  FillChar(lAction,SizeOf(lAction),0);
  lAction.sa_flags:=SA_SIGINFO;
  lAction.sa_handler:=@HandleUsr2;
  FpSigEmptySet(lAction.sa_mask);
  if FpSigAction(SIGUSR2,@lAction,nil)<>0 then
    Halt(1);
  lAction.sa_handler:=@HandleUsr1;
  FpSigAddSet(lAction.sa_mask,SIGUSR2);
  { a signal in the second half of the mask }
  FpSigAddSet(lAction.sa_mask,40);
  if FpSigAction(SIGUSR1,@lAction,nil)<>0 then
    Halt(2);
  FpKill(FpGetPid,SIGUSR1);
  if Order<>'1a2' then
    begin
      WriteLn('order ',Order,', expected 1a2');
      Halt(3);
    end;
  { the kernel returns the mask }
  FillChar(lOld,SizeOf(lOld),$FF);
  if FpSigAction(SIGUSR1,nil,@lOld)<>0 then
    Halt(4);
  if (FpSigIsMember(lOld.sa_mask,SIGUSR2)<>1) or (FpSigIsMember(lOld.sa_mask,SIGHUP)<>0) or
     (FpSigIsMember(lOld.sa_mask,40)<>1) or (FpSigIsMember(lOld.sa_mask,41)<>0) then
    begin
      WriteLn('wrong mask returned');
      Halt(5);
    end;
  WriteLn('ok');
end.
