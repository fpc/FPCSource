unit cycle_reload_classref1_bird;

{$mode objfpc}

interface

uses cycle_reload_classref1_ant;

function Fly(x: integer): integer;
function Mul(x: integer): integer; inline;

implementation

function Fly(x: integer): integer;
begin
  Result:=x+TAnt.InstanceSize;
end;

function Mul(x: integer): integer;
begin
  Result:=x*2;
end;

end.
