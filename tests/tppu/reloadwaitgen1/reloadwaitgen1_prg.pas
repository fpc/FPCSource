program reloadwaitgen1_prg;

{$mode objfpc}

uses reloadwaitgen1_ant, reloadwaitgen1_bird;

begin
  if AntFun(5)<>6 then
    Halt(1);
end.
