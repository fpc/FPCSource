{ %OPT=-gt }
{ %RECOMPILE }

{ inline variables: an inline routine that declares inline variables and constants is inlined
  from its unit's ppu -- sibling variables of one name, an inline constant under local
  variable trashing, managed records, objects and arrays; the second compilation loads the
  unit instead of compiling it }
program tinlvar10;

{$mode objfpc}

uses
  uinlvar10;

{ a call that is not inlined is an error here }
{$warn 6058 error}
function Calls(n: longint): longint;
begin
  result := Sum(n) * 100 + Scale(n + 3);
  if Checked(41 * n) <> -84 then
    Halt(7);
end;
{ on Windows a try..finally is a routine of its own, and one with such a routine is not inlined }
{$ifdef windows}
{$warn 6058 on}
{$endif windows}
function ManagedCalls(n: longint): longint;
begin
  result := CountedRecord(n) + CountedArray(n);
  if (Initialized <> n + 3) or (Finalized <> n + 3) then
    Halt(2);
  result := result + CountedRecord(1) + CountedArray(1);
  if (Initialized <> n + 7) or (Finalized <> n + 7) then
    Halt(3);
  if Names('ab') <> 35 then
    Halt(4);
  if Names('') <> 11 then
    Halt(5);
end;
{$warn 6058 on}

begin
  { Sum(1) = 2 + 2*2 + 3 = 9; Scale(4) = 4*2 + 5 = 13 }
  if Calls(1) <> 913 then
    Halt(1);
  { CountedRecord(2) = 102 + 101, CountedArray(2) = 202, then 101 + 201 }
  if ManagedCalls(2) <> 707 then
    Halt(6);
  Writeln('ok');
end.
