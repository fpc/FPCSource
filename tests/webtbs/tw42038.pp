{ %OPT=-O2 }
{ The implicit finally of a function that frees a temporary ansistring calls
  fpc_popaddrstack and fpc_ansistr_decr_ref. A floating point function result
  must not be kept in a volatile register across these helper calls. FreeMem
  is hooked here so that it uses the floating point registers. }
program tw42038;

{$mode objfpc}{$H+}

var
  OldMM, NewMM: TMemoryManager;
  Seed: double = 3.0;
  Sink: double;

function ClobberFreeMem(p: pointer): ptruint;
begin
  Sink := Seed * 7.0 + 1.0;
  Result := OldMM.FreeMem(p);
end;

function ClobberFreeMemSize(p: pointer; Size: ptruint): ptruint;
begin
  Sink := Seed * 7.0 + 1.0;
  Result := OldMM.FreeMemSize(p, Size);
end;

function ParseSingle(const s: string): single;
var
  errPos: integer;
begin
  val(copy(s,1,length(s)),result,errPos);
end;

function ParseDouble(const s: string): double;
var
  errPos: integer;
begin
  val(copy(s,1,length(s)),result,errPos);
end;

procedure Check(const Name: string; Value, Expected: double);
begin
  if Value <> Expected then
  begin
    writeln(Name, ' = ', Value, ', expected ', Expected);
    SetMemoryManager(OldMM);
    Halt(1);
  end;
end;

begin
  GetMemoryManager(OldMM);
  NewMM := OldMM;
  NewMM.FreeMem := @ClobberFreeMem;
  NewMM.FreeMemSize := @ClobberFreeMemSize;
  SetMemoryManager(NewMM);
  Check('single', ParseSingle('10'), 10.0);
  Check('double', ParseDouble('10'), 10.0);
  Check('single', ParseSingle('1.5'), 1.5);
  Check('double', ParseDouble('-2.25'), -2.25);
  SetMemoryManager(OldMM);
  writeln('ok');
end.
