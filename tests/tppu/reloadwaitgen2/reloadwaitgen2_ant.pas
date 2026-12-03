unit reloadwaitgen2_ant;

{$mode objfpc}

interface

function AntFun: LongInt;

implementation

uses reloadwaitgen2_bird;

function AntFun: LongInt;
begin
  Result:=BirdFun(1);
end;

end.
