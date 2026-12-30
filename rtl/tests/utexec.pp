{$mode objfpc}
{$h+}
unit utexec;

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils;
{$ENDIF FPC_DOTTEDUNITS}

Implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

const
  comparestr='-Fu/usr/local/lib/fpc/1.0.10/units/freebsd/rtl/*';

Function IsExecInvocation : Boolean;

begin
  Result:=ParamStr(1)=comparestr
end;

Function TestExecInvocation : Boolean;

var
  i : Longint;

begin
  I:=1;
  Result:=True;
  While Result and (I<=11) do
    begin
    Result:=ParamStr(i)=comparestr;
    Inc(i);
    end;
  Result:=Result and (paramstr(12)='');
end;

Function TestExecuteProcess : TTestString;

var
  cmd,cmdline : String;
  i           : Longint;


begin
  cmd:=ParamStr(0);
  cmdline:='';
  for i:=0 to 10 do
   begin
   if Cmdline<>'' then
     CmdLine:=CmdLine+' ';
   cmdline:=cmdline+comparestr;
   end;
  for i:=1 to 4 do
    if Not AssertEquals('Exit code of execution '+IntToStr(I),0,ExecuteProcess(cmd,cmdline)) Then exit;
  // test illegal command
  try
    ExecuteProcess('afsdfdas',cmdline);
    Result:='Failed to raise exception for unknown command';
  except
    Result:=''
  end;
end;

begin
  if IsExecInvocation then
    Halt(Ord(not TestExecInvocation));
  SysUtilsTest('TestExecuteProcess',@TestExecuteProcess);
end.
