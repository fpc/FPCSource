{ Runs tests in a child process, for tests that change or end the process. Unix only. }
unit utchild;

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.PUnit;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit;
{$ENDIF FPC_DOTTEDUNITS}

// Adds a test that runs in a forked child process
Function AddChildTest(Const ATestName : ShortString; ARun : TTestRun; ASuite : PSuite) : PTest;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  UnixApi.Base, System.SysUtils, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  BaseUnix, SysUtils, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

const
  ChildFailed = 1;
  ChildIgnored = 2;

// Runs ARun, writes its error message to AHandle and ends the process
Procedure RunChild(ARun : TTestRun; AHandle : cint);

var
  Msg : TTestString;
  Text : UTF8String;
  ExitStatus : cint;

begin
  Msg:='';
  try
    Msg:=ARun();
  except
    on E : Exception do
      Msg:=E.ClassName+': '+E.Message;
    on E : TObject do
      Msg:=E.ToString;
  end;
  ExitStatus:=0;
  if GetCurrentResult^.TestResult=trTestIgnore then
    ExitStatus:=ChildIgnored
  else if (Msg<>'') or not (GetCurrentResult^.TestResult in [trEmpty,trOK]) then
    ExitStatus:=ChildFailed;
  if Msg='' then
    Msg:=GetCurrentResult^.TestMessage;
  Text:=UTF8Encode(Msg);
  if Text<>'' then
    FpWrite(AHandle,PAnsiChar(Text),Length(Text));
  FpExit(ExitStatus);
end;


// Runs the function in the data of the current test in a child process
Function RunTestInChild : TTestString;

var
  Pipe : TFilDes;
  PID : TPid;
  Status : cint;
  Count : TSsize;
  Buf : Array[0..255] of AnsiChar;
  Text,Part : UTF8String;

begin
  Result:='';
  AssertEquals('Create a pipe',0,FpPipe(Pipe));
  Flush(Output);
  PID:=FpFork;
  if PID=0 then
    begin
    FpClose(Pipe[0]);
    RunChild(TTestRun(GetCurrentTest^.Data),Pipe[1]);
    end;
  FpClose(Pipe[1]);
  Text:='';
  if PID>0 then
    begin
    repeat
      Count:=FpRead(Pipe[0],@Buf,SizeOf(Buf));
      if Count>0 then
        begin
        SetString(Part,PAnsiChar(@Buf),Count);
        Text:=Text+Part;
        end;
    until (Count=0) or ((Count<0) and (FpGetErrno<>ESysEINTR));
    Status:=0;
    while (FpWaitPid(PID,Status,0)<0) and (FpGetErrno=ESysEINTR) do
      ;
    end;
  FpClose(Pipe[0]);
  AssertTrue('Fork',PID>0);
  AssertTrue('The child process ends without a signal, wait status '+IntToStr(Status),WIFEXITED(Status));
  case WEXITSTATUS(Status) of
    0 : AssertPassed;
    ChildIgnored : Ignore(TTestString(Text));
  else
    if Text='' then
      Text:='The child process ends with exit status '+IntToStr(WEXITSTATUS(Status));
    Fail(TTestString(Text));
  end;
end;


Function AddChildTest(Const ATestName : ShortString; ARun : TTestRun; ASuite : PSuite) : PTest;

begin
  Result:=CheckAdded(ATestName,AddTest(ATestName,@RunTestInChild,ASuite));
  Result^.Data:=Pointer(ARun);
end;


end.
