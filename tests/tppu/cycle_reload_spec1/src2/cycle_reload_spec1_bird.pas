unit cycle_reload_spec1_bird;

{$mode objfpc}

interface

uses cycle_reload_spec1_ant;

function Fly(x: integer): integer;

implementation

function Fly(x: integer): integer;
var
  Ant: specialize TAnt<integer>;
begin
  Ant:=specialize TAnt<integer>.Create;
  Result:=Ant.Id(x)+2;
end;

end.
