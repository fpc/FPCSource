{ %NORUN }
{ %OPT=-vnh }
{ %SCANMESSAGES=5024,5025 }

{ Message switches still hold after generics have been specialized, one right
  after the other. More than 255 of them can be recorded with a generic. }
program tw41351;

{$mode objfpc}
{$modeswitch advancedrecords}

{$hints off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}
{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}{$warn 5025 off}

type
  generic Gen<T> = record
    class function Dummy(a, unused: T): T; static;
  end;

class function Gen.Dummy(a, unused: T): T;
var
  v: T;
begin
  v := a;
  Result := v;
end;
{$hints on}

procedure Specializations;
begin
  if specialize Gen<LongWord>.Dummy(1, 0) <> 1 then
    halt(1);
  if specialize Gen<QWord>.Dummy(2, 0) <> 2 then
    halt(2);
end;

procedure NoNote;
var
  unused: LongInt;
begin
end;

procedure Hint(unused: LongInt);  { @msg=5024 }
begin
end;

begin
  Specializations;
  NoNote;
  Hint(1);
end.
