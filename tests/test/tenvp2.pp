{ %target=linux }

{ CurrentEnvP and the environment routines follow the changes of the C library }
program tenvp2;

{$mode objfpc}{$H+}

uses
  cthreads, SysUtils, Dos;

function setenv(name, value: PAnsiChar; overwrite: longint): longint; cdecl; external 'c';
function clearenv: longint; cdecl; external 'c';

procedure fail(aCode: longint; const aMessage: string);

begin
  writeln(aMessage);
  halt(aCode);
end;


function listed(aEnv: PPAnsiChar; const aEntry: string): boolean;

begin
  listed:=false;
  if aEnv=nil then
    exit;
  while aEnv^<>nil do
    begin
      if strpas(aEnv^)=aEntry then
        exit(true);
      inc(aEnv);
    end;
end;


var
  lCount: longint;

begin
  lCount:=GetEnvironmentVariableCount;
  setenv('TENVP2','yes',1);
  if not listed(CurrentEnvP,'TENVP2=yes') then
    fail(1,'CurrentEnvP does not list a variable set with setenv');
  if GetEnvironmentVariable('TENVP2')<>'yes' then
    fail(2,'GetEnvironmentVariable does not see a variable set with setenv');
  if Dos.GetEnv('TENVP2')<>'yes' then
    fail(3,'Dos.GetEnv does not see a variable set with setenv');
  if ExecuteProcess('/bin/sh',['-c','test "$TENVP2" = yes'])<>0 then
    fail(4,'ExecuteProcess does not pass a variable set with setenv');
  if GetEnvironmentVariableCount<>lCount+1 then
    fail(10,'GetEnvironmentVariableCount does not count a variable set with setenv');
  clearenv;
  if CurrentEnvP<>nil then
    fail(5,'CurrentEnvP is not nil after clearenv');
  if GetEnvironmentVariable('TENVP2')<>'' then
    fail(6,'GetEnvironmentVariable sees a variable after clearenv');
  if GetEnvironmentString(1)<>'' then
    fail(7,'GetEnvironmentString gives a string after clearenv');
  if GetEnvironmentVariableCount<>0 then
    fail(11,'GetEnvironmentVariableCount is not 0 after clearenv');
  if Dos.EnvCount<>0 then
    fail(8,'Dos.EnvCount is not 0 after clearenv');
  if Dos.EnvStr(1)<>'' then
    fail(9,'Dos.EnvStr gives a string after clearenv');
  writeln('ok');
end.
