{ %target=linux }
{ Poll, mmap, open and termios constants of the kernel ABI per CPU, issue #42251 }
program tlinuxconst;

{$mode objfpc}{$h+}

uses
  BaseUnix, TermIO;

var
  lErrors: Integer;

// Write aName with both values and count an error when aActual differs from aExpected
procedure Check(const aName: string; aActual, aExpected: Int64);

begin
  if aActual<>aExpected then
    begin
    writeln(aName,' is ',aActual,', the kernel has ',aExpected);
    Inc(lErrors);
    end;
end;


begin
  lErrors:=0;
{$if defined(cpumips) or defined(cpumipsel)}
  Check('POLLWRNORM',POLLWRNORM,$4);
  Check('POLLWRBAND',POLLWRBAND,$100);
  Check('MAP_GROWSDOWN',MAP_GROWSDOWN,$1000);
  Check('MAP_DENYWRITE',MAP_DENYWRITE,$2000);
  Check('MAP_EXECUTABLE',MAP_EXECUTABLE,$4000);
  Check('MAP_LOCKED',MAP_LOCKED,$8000);
  Check('MAP_NORESERVE',MAP_NORESERVE,$400);
  Check('O_DSYNC',O_DSYNC,$10);
  Check('O_SYNC',O_SYNC,$4010);
  Check('FLUSHO',FLUSHO,$2000);
{$elseif defined(cpusparc) or defined(cpusparc64)}
  Check('POLLWRNORM',POLLWRNORM,$4);
  Check('POLLWRBAND',POLLWRBAND,$100);
  Check('MAP_GROWSDOWN',MAP_GROWSDOWN,$200);
  Check('MAP_DENYWRITE',MAP_DENYWRITE,$800);
  Check('MAP_EXECUTABLE',MAP_EXECUTABLE,$1000);
  Check('MAP_LOCKED',MAP_LOCKED,$100);
  Check('MAP_NORESERVE',MAP_NORESERVE,$40);
  Check('O_DSYNC',O_DSYNC,$2000);
  Check('O_SYNC',O_SYNC,$802000);
  Check('FLUSHO',FLUSHO,$2000);
{$elseif defined(cpux86_64) or defined(cpui386) or defined(cpuarm)}
  Check('POLLWRNORM',POLLWRNORM,$100);
  Check('POLLWRBAND',POLLWRBAND,$200);
  Check('MAP_GROWSDOWN',MAP_GROWSDOWN,$100);
  Check('MAP_DENYWRITE',MAP_DENYWRITE,$800);
  Check('MAP_EXECUTABLE',MAP_EXECUTABLE,$1000);
  Check('MAP_LOCKED',MAP_LOCKED,$2000);
  Check('MAP_NORESERVE',MAP_NORESERVE,$4000);
  Check('O_DSYNC',O_DSYNC,$1000);
  Check('O_SYNC',O_SYNC,$101000);
  Check('FLUSHO',FLUSHO,$1000);
{$else}
  writeln('no kernel values for this CPU, skipped');
  writeln('ok');
  halt(0);
{$endif}
  Check('EXTA',EXTA,14);
  Check('EXTB',EXTB,15);
  if lErrors>0 then
    halt(1);
  writeln('ok');
end.
