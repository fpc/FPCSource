{ Runs NeedRTLAnsi of UTF8Utils in a child process with a given environment }
unit UTNeedRTLAnsi;

{$mode objfpc}{$H+}

interface

// Stops the program with the result of NeedRTLAnsi as exit code when it is the child process
procedure RunAsChild;
// Checks the result of NeedRTLAnsi in a child process with aEnv as complete environment
procedure CheckNeedRTLAnsi(const aMsg: AnsiString; aExpected: Boolean; const aEnv: array of AnsiString);

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.PUnit, UnixApi.Base, System.Unicode.Utf8Utils;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit, BaseUnix, UTF8Utils;
{$ENDIF FPC_DOTTEDUNITS}

const
  ChildArg = 'child';


procedure RunAsChild;

begin
  if ParamStr(1)=ChildArg then
    Halt(Ord(NeedRTLAnsi));
end;


procedure CheckNeedRTLAnsi(const aMsg: AnsiString; aExpected: Boolean; const aEnv: array of AnsiString);

var
  lProgram: AnsiString;
  lArgs: array[0..2] of PAnsiChar;
  lEnv: array of PAnsiChar;
  lPid: TPid;
  lStatus: cint;
  i: Integer;

begin
  lProgram:=ParamStr(0);
  lArgs[0]:=PAnsiChar(lProgram);
  lArgs[1]:=ChildArg;
  lArgs[2]:=nil;
  SetLength(lEnv,Length(aEnv)+1);
  for i:=0 to High(aEnv) do
    lEnv[i]:=PAnsiChar(aEnv[i]);
  lEnv[Length(aEnv)]:=nil;
  lPid:=FpFork;
  if lPid=0 then
    begin
    FpExecve(lArgs[0],@lArgs[0],@lEnv[0]);
    FpExit(127);
    end;
  lStatus:=0;
  AssertEquals(aMsg+': wait for the child process',Int64(lPid),Int64(FpWaitPid(lPid,@lStatus,0)));
  AssertTrue(aMsg+': the child process exits normally',WIFEXITED(lStatus));
  AssertEquals(aMsg,Ord(aExpected),WEXITSTATUS(lStatus));
end;


end.
