{ %TARGET=win32,win64,wince,linux,android }
{ %skipcpu=jvm,xtensa }
{ a generic routine whose calling convention is given only on its
  implementation passes it on to its specializations: here safecall, whose
  wrapper turns the exception into ESafecallException }
program tgenspeccall5;

{$mode objfpc}{$H+}

uses
  SysUtils, ugenspeccall5;

var
  pass: boolean;
begin
  pass:=false;
  try
    specialize Fail<LongInt>(1);
  except
    on E: ESafecallException do
      pass:=true;
  end;
  if not pass then
    halt(1);
end.
