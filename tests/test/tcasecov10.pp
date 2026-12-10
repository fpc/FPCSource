{ %opt=-Sew }
{ %norun }
{$mode objfpc}
{$inline on}

{ Simplifying a case statement after inlining a routine must not emit
  Warning (6060) "Case statement does not handle all possible cases". }

function MapSpecial(x: Word): Word; inline;
begin
  Result := x;
  case x of
    0: Result := 10;
    1: Result := 20;
  end;
end;

function TestCaller: Word;
begin
  Result := MapSpecial(65001);
end;

begin
  if TestCaller <> 65001 then
    Halt(1);
end.
