{ %target=linux,freebsd }
{ %skiptarget=$nosharedlib }
{ %norun }

{ library that checks the environment its host changed after loading it }
library tenvp1a;

{$mode objfpc}{$H+}

uses
  cthreads, cwstring, SysUtils;

function check: longint; cdecl;

var
  lCount, i: longint;
  lFound: boolean;

begin
  if GetEnvironmentVariable('TENVP1_1000')<>'1' then
    begin
      writeln('GetEnvironmentVariable does not see a variable the host set');
      exit(1);
    end;
  lCount:=GetEnvironmentVariableCount;
  if lCount<1000 then
    begin
      writeln('GetEnvironmentVariableCount gives ',lCount,', not all variables the host set');
      exit(2);
    end;
  lFound:=false;
  for i:=1 to lCount do
    if GetEnvironmentString(i)='TENVP1_1000=1' then
      lFound:=true;
  if not lFound then
    begin
      writeln('GetEnvironmentString does not list a variable the host set');
      exit(3);
    end;
  check:=0;
end;

exports
  check;

end.
