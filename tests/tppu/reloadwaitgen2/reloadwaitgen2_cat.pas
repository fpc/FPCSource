unit reloadwaitgen2_cat;

{$mode objfpc}

interface

type
  TCat = class
    Value: LongInt;
  end;

  generic TGenCat<T> = class
    Item: T;
    function Get: T;
  end;

implementation

uses reloadwaitgen2_ant;

function TGenCat.Get: T;
begin
  Result:=Item;
end;

end.
