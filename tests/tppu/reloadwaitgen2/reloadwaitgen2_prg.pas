program reloadwaitgen2_prg;

{$mode objfpc}

uses reloadwaitgen2_bird, reloadwaitgen2_ant, reloadwaitgen2_cat;

begin
  if BirdFun(5)<>6 then
    Halt(1);
end.
