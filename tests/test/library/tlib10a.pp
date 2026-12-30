{ %norun }
{ %target=win32,win64,linux,darwin,freebsd,android }
{ %neededafter }

{ the library of tlib10b.pp }
library tlib10a;

{$mode objfpc}

{$ifdef unix}
uses
  cthreads;
{$endif unix}

threadvar
  Count: longint;

function Touch: longint;
begin
  inc(Count);
  Result:=Count;
end;

var
  One: double = 1;
  Ten: double = 10;
  Tenth: double;

function Divide(p: pointer): ptrint;
begin
  Tenth:=One/Ten;
  Result:=0;
end;

{ 1/10 as a thread calculates it that the library starts }
function TenthOfThread: double;
begin
  WaitForThreadTerminate(BeginThread(@Divide),0);
  Result:=Tenth;
end;

{ dlsym puts the prefix of C in front of a name on Darwin }
exports
  Touch {$ifdef darwin}name '_Touch'{$endif},
  TenthOfThread {$ifdef darwin}name '_TenthOfThread'{$endif};

end.
