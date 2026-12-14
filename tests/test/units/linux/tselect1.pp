{ %target=linux }
{ FpSelect returns the remaining time in TimeOut like the select system call,
  and accepts tv_usec>=1000000 like select; SerReadTimeout of the serial unit
  depends on the remaining time }
program tselect1;

{$mode objfpc}{$h+}

uses
  BaseUnix;

var
  lPipe: TFilDes;
  lReadSet: TFDSet;
  lTimeOut: TTimeVal;
  lRes: cint;
  lByte: Byte;


// Halt with aCode and write aMsg when aOk is false
procedure Check(aCode: Integer; aOk: Boolean; const aMsg: string);

begin
  if not aOk then
    begin
    writeln('check ',aCode,' failed: ',aMsg);
    halt(aCode);
    end;
end;


function TimeOutStr: string;

var
  s1,s2: string;

begin
  str(lTimeOut.tv_sec,s1);
  str(lTimeOut.tv_usec,s2);
  Result:=s1+' s '+s2+' us';
end;


procedure SetReadSet;

begin
  fpFD_ZERO(lReadSet);
  fpFD_SET(lPipe[0],lReadSet);
end;


begin
  Check(1,fpPipe(lPipe)=0,'fpPipe failed');

  { no data: the time out expires, the remaining time is 0 }
  SetReadSet;
  lTimeOut.tv_sec:=0;
  lTimeOut.tv_usec:=200000;
  lRes:=fpSelect(lPipe[0]+1,@lReadSet,nil,nil,@lTimeOut);
  Check(2,lRes=0,'fpSelect without data did not time out');
  Check(3,(lTimeOut.tv_sec=0) and (lTimeOut.tv_usec=0),'remaining time after the time out is '+TimeOutStr+', expected 0');

  { data available: returns at once, the remaining time is nearly the time out }
  lByte:=1;
  Check(4,fpWrite(lPipe[1],lByte,1)=1,'fpWrite failed');
  SetReadSet;
  lTimeOut.tv_sec:=10;
  lTimeOut.tv_usec:=0;
  lRes:=fpSelect(lPipe[0]+1,@lReadSet,nil,nil,@lTimeOut);
  Check(5,lRes=1,'fpSelect with data did not return 1');
  Check(6,(lTimeOut.tv_sec>=9) and (lTimeOut.tv_sec<10),'remaining time is '+TimeOutStr+', expected between 9 and 10 s');

  { tv_usec>=1000000 is accepted }
  SetReadSet;
  lTimeOut.tv_sec:=0;
  lTimeOut.tv_usec:=1500000;
  lRes:=fpSelect(lPipe[0]+1,@lReadSet,nil,nil,@lTimeOut);
  Check(7,lRes=1,'fpSelect with tv_usec=1500000 did not return 1, errno '+HexStr(fpgeterrno,4));

  fpClose(lPipe[0]);
  fpClose(lPipe[1]);
  writeln('ok');
end.
