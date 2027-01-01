{ %target=linux }
{ status of child processes delivered by fpWaitPid and fpWait, and fpMMap with an
  offset: riscv32 has no wait4, and its mmap counts the offset in units of 4096 bytes }

{$mode objfpc}

uses
  ctypes,baseunix,unix;

procedure check(ok: boolean; code: longint);
  begin
    if not ok then
      begin
        writeln('check ',code,' failed, errno ',fpgeterrno);
        halt(code);
      end;
  end;


{ starts a child that exits with exitcode, or waits for a signal if exitcode<0 }
function child(exitcode: cint): tpid;
  begin
    result:=fpfork;
    if result=0 then
      begin
        if exitcode>=0 then
          fpexit(exitcode);
        while true do
          fppause;
      end;
    check(result>0,1);
  end;


var
  pid: tpid;
  st,fd: cint;
  p: pbyte;
  buf: array[0..2*65536-1] of byte;
  i: longint;
  name: ansistring;
begin
  pid:=child(200);
  check(fpwaitpid(pid,@st,0)=pid,2);
  check(wifexited(st) and (wexitstatus(st)=200),3);
  { the child is gone }
  check((fpwaitpid(pid,@st,0)=-1) and (fpgeterrno=ESysECHILD),4);

  pid:=child(3);
  check(fpwait(st)=pid,5);
  check(wifexited(st) and (wexitstatus(st)=3),6);

  { without status, any child of the process group }
  pid:=child(0);
  check(fpwaitpid(0,nil,0)=pid,7);

  pid:=child(-1);
  st:=12345;
  check((fpwaitpid(pid,@st,WNOHANG)=0) and (st=12345),8);
  check(fpkill(pid,SIGSTOP)=0,9);
  check(fpwaitpid(pid,@st,WUNTRACED)=pid,10);
  check(wifstopped(st) and (wstopsig(st)=SIGSTOP),11);
  check(fpkill(pid,SIGKILL)=0,12);
  check(fpwaitpid(-1,@st,0)=pid,13);
  check(wifsignaled(st) and (wtermsig(st)=SIGKILL),14);

  for i:=0 to high(buf) do
    buf[i]:=i div 65536+1;
  name:='twaitpid1.tmp';
  fd:=fpopen(name,O_RDWR or O_CREAT or O_TRUNC,&600);
  check(fd>=0,15);
  check(fpwrite(fd,buf,sizeof(buf))=sizeof(buf),16);
  { the offset must be a multiple of the page size }
  p:=fpmmap(nil,4096,PROT_READ,MAP_PRIVATE,fd,65536);
  check(p<>pbyte(MAP_FAILED),17);
  check((p[0]=2) and (p[4095]=2),18);
  fpmunmap(p,4096);
  fpclose(fd);
  fpunlink(name);
  writeln('ok');
end.
