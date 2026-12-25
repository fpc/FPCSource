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


// Check the mmap flags against the kernel values
procedure CheckMap(aGrowsDown, aDenyWrite, aExecutable, aLocked, aNoReserve: Int64);

begin
  Check('MAP_GROWSDOWN',MAP_GROWSDOWN,aGrowsDown);
  Check('MAP_DENYWRITE',MAP_DENYWRITE,aDenyWrite);
  Check('MAP_EXECUTABLE',MAP_EXECUTABLE,aExecutable);
  Check('MAP_LOCKED',MAP_LOCKED,aLocked);
  Check('MAP_NORESERVE',MAP_NORESERVE,aNoReserve);
end;


// Check the open flags against the kernel values
procedure CheckOpen(aDSync, aSync, aDirectory, aNoFollow, aDirect: Int64);

begin
  Check('O_DSYNC',O_DSYNC,aDSync);
  Check('O_SYNC',O_SYNC,aSync);
  Check('O_DIRECTORY',O_DIRECTORY,aDirectory);
  Check('O_NOFOLLOW',O_NOFOLLOW,aNoFollow);
  Check('O_DIRECT',O_DIRECT,aDirect);
end;


begin
  lErrors:=0;
{$if defined(cpumips) or defined(cpumipsel)}
  Check('POLLWRNORM',POLLWRNORM,$4);
  Check('POLLWRBAND',POLLWRBAND,$100);
  CheckMap($1000,$2000,$4000,$8000,$400);
  CheckOpen($10,$4010,$10000,$20000,$8000);
  Check('FLUSHO',FLUSHO,$2000);
{$elseif defined(cpusparc) or defined(cpusparc64)}
  Check('POLLWRNORM',POLLWRNORM,$4);
  Check('POLLWRBAND',POLLWRBAND,$100);
  CheckMap($200,$800,$1000,$100,$40);
  CheckOpen($2000,$802000,$10000,$20000,$100000);
  Check('FLUSHO',FLUSHO,$2000);
{$elseif defined(cpupowerpc) or defined(cpupowerpc64)}
  Check('POLLWRNORM',POLLWRNORM,$100);
  Check('POLLWRBAND',POLLWRBAND,$200);
  CheckMap($100,$800,$1000,$80,$40);
  CheckOpen($1000,$101000,$4000,$8000,$20000);
  Check('FLUSHO',FLUSHO,$800000);
{$elseif defined(cpuarm) or defined(cpuaarch64) or defined(cpum68k)}
  Check('POLLWRNORM',POLLWRNORM,$100);
  Check('POLLWRBAND',POLLWRBAND,$200);
  CheckMap($100,$800,$1000,$2000,$4000);
  CheckOpen($1000,$101000,$4000,$8000,$10000);
  Check('FLUSHO',FLUSHO,$1000);
{$elseif defined(cpux86_64) or defined(cpui386)}
  Check('POLLWRNORM',POLLWRNORM,$100);
  Check('POLLWRBAND',POLLWRBAND,$200);
  CheckMap($100,$800,$1000,$2000,$4000);
  CheckOpen($1000,$101000,$10000,$20000,$4000);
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
