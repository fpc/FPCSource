{ TryGetMem: nil from the default heap where it cannot allocate, its fallback
  to a manager's GetMem, and what SetMemoryManager keeps of the default heap's
  TryGetMem }
program ttrygetmem1;

{$mode objfpc}

uses
  SysUtils;

var
  failures: longint = 0;
  fixtureGetMemCalls: longint = 0;
  fixtureTryGetMemCalls: longint = 0;
  defaultMM, fixtureMM: TMemoryManager;

procedure check(ok: boolean; const what: shortstring);
begin
  if not ok then
    begin
      writeln('FAIL: ', what);
      inc(failures);
    end;
end;

{ a manager whose GetMem counts its calls, and whose TryGetMem refuses
  anything above half the address space without asking another manager }
function FixtureGetMem(size: ptruint): pointer;
begin
  inc(fixtureGetMemCalls);
  result := defaultMM.GetMem(size);
end;

function FixtureTryGetMem(size: ptruint): pointer;
begin
  inc(fixtureTryGetMemCalls);
  if size > high(ptruint) div 2 then
    result := nil
  else
    result := defaultMM.GetMem(size);
end;

procedure checkAllocates(size: ptruint; const what: shortstring);
var
  p: pointer;
begin
  p := TryGetMem(size);
  check(assigned(p), what);
  if assigned(p) then
    FreeMem(p);
end;

procedure checkDefaultHeap;
var
  p: pointer;
  failed: boolean;
begin
  checkAllocates(16, 'TryGetMem(16) returned nil');
{$if defined(windows) or defined(linux) or defined(darwin)}
  checkAllocates(64 * 1024, 'TryGetMem(64 KB) returned nil');
  checkAllocates(4 * 1024 * 1024, 'TryGetMem(4 MB) returned nil');
{$endif}
  p := TryGetMem(high(ptruint));
  check(p = nil, 'TryGetMem(high(ptruint)) did not return nil');
  check(not ReturnNilIfGrowHeapFails, 'ReturnNilIfGrowHeapFails changed');
  checkAllocates(16, 'TryGetMem(16) after a refused request returned nil');
  ReturnNilIfGrowHeapFails := true;
  p := TryGetMem(high(ptruint));
  check((p = nil) and ReturnNilIfGrowHeapFails, 'ReturnNilIfGrowHeapFails set beforehand was changed');
  ReturnNilIfGrowHeapFails := false;

  { GetMem still fails for the request TryGetMem refused }
  failed := false;
  p := nil;
  try
    p := GetMem(high(ptruint));
  except
    on EOutOfMemory do
      failed := true;
  end;
  check(failed and (p = nil), 'GetMem(high(ptruint)) did not fail after TryGetMem refused it');
end;

var
  p: pointer;
  mm, readback: TMemoryManager;
begin
  GetMemoryManager(defaultMM);
{$if defined(windows) or defined(linux) or defined(darwin)}
  { these targets use the RTL's own heap, which has a TryGetMem; a manager
    installed before the program starts, such as heaptrc's, may have none }
  if defaultMM.GetMem=@SysGetMem then
    check(assigned(defaultMM.TryGetMem), 'the default memory manager has no TryGetMem');
{$endif}
  if assigned(defaultMM.TryGetMem) then
    checkDefaultHeap
  else
    writeln('The default memory manager has no TryGetMem; the checks of the default heap are skipped');

  { a copy of the default manager with a GetMem of its own }
  mm := defaultMM;
  mm.GetMem := @FixtureGetMem;
  SetMemoryManager(mm);
  GetMemoryManager(readback);
  check(readback.TryGetMem = nil, 'the default TryGetMem was kept for a manager with its own GetMem');
  checkAllocates(16, 'TryGetMem through the manager''s GetMem returned nil');
  check(fixtureGetMemCalls = 1, 'TryGetMem did not fall back to the manager''s GetMem');
  SetMemoryManager(defaultMM);

  { a manager with a TryGetMem of its own }
  fixtureMM := defaultMM;
  fixtureMM.GetMem := @FixtureGetMem;
  fixtureMM.TryGetMem := @FixtureTryGetMem;
  SetMemoryManager(fixtureMM);
  GetMemoryManager(readback);
  check(readback.TryGetMem = @FixtureTryGetMem, 'the manager''s own TryGetMem was not kept');
  checkAllocates(16, 'TryGetMem through the manager''s TryGetMem returned nil');
  p := TryGetMem(high(ptruint));
  check(p = nil, 'the nil of the manager''s TryGetMem was not returned');
  check((fixtureTryGetMemCalls = 2) and (fixtureGetMemCalls = 1), 'the manager''s TryGetMem was not the one called');

  { a copy of the default manager made while another manager is installed }
  mm := defaultMM;
  mm.GetMem := @FixtureGetMem;
  SetMemoryManager(mm);
  GetMemoryManager(readback);
  check(readback.TryGetMem = nil, 'the default TryGetMem was kept for a copy installed over another manager');

  { the default manager set again keeps its TryGetMem }
  SetMemoryManager(defaultMM);
  GetMemoryManager(readback);
  check(readback.TryGetMem = defaultMM.TryGetMem, 'the default TryGetMem was lost');

  if failures <> 0 then
    halt(1);
  writeln('ok');
end.
