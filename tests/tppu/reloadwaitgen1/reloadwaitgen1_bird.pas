unit reloadwaitgen1_bird;

{$mode objfpc}

interface

type
  TBird = class
    Value: LongInt;
  end;

  generic TGenBird<T> = class
    Item: T;
    function Get: T;
  end;

implementation

uses reloadwaitgen1_ant;

function TGenBird.Get: T;
begin
  Result:=Item;
end;

end.
