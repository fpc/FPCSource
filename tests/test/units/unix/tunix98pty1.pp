{ %target=linux,freebsd,netbsd,openbsd }
{ The functions that open a pseudo terminal }
program tunix98pty1;

{$mode objfpc}

uses
  BaseUnix, unix98pty;

procedure Check(aCode: Integer; aOk: Boolean; const aMsg: string);
begin
  if not aOk then
    begin
    writeln('check ',aCode,' failed: ',aMsg);
    halt(aCode);
    end;
end;

var
  lMaster: cint;
  lName: PAnsiChar;
begin
  lMaster:=fpposix_openpt(O_RDWR or O_NOCTTY);
  Check(1,lMaster>=0,'posix_openpt');
  Check(2,(fpFcntl(lMaster,F_GETFL) and 3)=O_RDWR,'the flags of the master');
  Check(3,fpgrantpt(lMaster)=0,'grantpt');
  Check(4,fpunlockpt(lMaster)=0,'unlockpt');
  lName:=fpptsname(lMaster);
  Check(5,Assigned(lName),'ptsname');
  Check(6,fpOpen(lName,O_RDWR or O_NOCTTY)>=0,'open the slave');
  writeln('ok');
end.
