{ %target=linux }
program tmsgctl;

{$mode objfpc}{$h+}

uses
  BaseUnix, UnixType, ipc;

type
  TGuardedDs = record
    Ds: TMSQid_ds;
    Guard: array[0..63] of Byte;
  end;

  TTestMsg = record
    mtype: clong;
    mtext: array[0..7] of AnsiChar;
  end;

const
  cGuardByte = $5A;
  cMsgSize = 6;

var
  gQueue: cint;


// Reports a failed check, removes the queue and stops with aCode.
procedure Check(aCondition: Boolean; aCode: Integer; const aMsg: String);

begin
  if aCondition then
    exit;
  writeln('Failed: ',aMsg);
  if gQueue>=0 then
    msgctl(gQueue,IPC_RMID,nil);
  halt(aCode);
end;


var
  lBuf: TGuardedDs;
  lMsg: TTestMsg;
  lIdx: Integer;
  lGuardIntact: Boolean;

begin
  gQueue:=msgget(IPC_PRIVATE,IPC_CREAT or &600);
  Check(gQueue>=0,1,'msgget creates a private queue');
  lMsg.mtype:=1;
  lMsg.mtext:='hello';
  Check(msgsnd(gQueue,PMsgBuf(@lMsg),cMsgSize,0)=0,2,'msgsnd sends one message');
  FillChar(lBuf,SizeOf(lBuf),cGuardByte);
  Check(msgctl(gQueue,IPC_STAT,@lBuf.Ds)=0,3,'msgctl IPC_STAT succeeds');
  lGuardIntact:=True;
  for lIdx:=Low(lBuf.Guard) to High(lBuf.Guard) do
    if lBuf.Guard[lIdx]<>cGuardByte then
      lGuardIntact:=False;
  Check(lGuardIntact,4,'msgctl IPC_STAT writes nothing behind TMSQid_ds');
  Check((lBuf.Ds.msg_perm.mode and &777)=&600,5,'msg_perm.mode is the mode given to msgget');
  Check(lBuf.Ds.msg_stime<>0,6,'msg_stime is set after msgsnd');
  Check(lBuf.Ds.msg_qnum=1,7,'msg_qnum is the number of queued messages');
  Check(lBuf.Ds.msg_cbytes=cMsgSize,8,'msg_cbytes is the size of the queued message');
  Check(lBuf.Ds.msg_qbytes>0,9,'msg_qbytes is the queue limit');
  Check(lBuf.Ds.msg_lspid=ipc_pid_t(fpgetpid),10,'msg_lspid is the pid of the sender');
  Check(lBuf.Ds.msg_lrpid=0,11,'msg_lrpid is 0 before any msgrcv');
  msgctl(gQueue,IPC_RMID,nil);
  writeln('ok');
end.
