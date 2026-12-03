unit reloadwaitgen2_bird;

{$mode objfpc}

interface

uses reloadwaitgen2_cat;

function BirdFun(v: LongInt): LongInt; inline;

implementation

type
  TCatCat = specialize TGenCat<TCat>;

var
  g: TCatCat;

function BirdFun(v: LongInt): LongInt;
begin
  Result:=(v+2)-1 { changed };
end;

initialization
  g:=TCatCat.Create;
  g.Item:=TCat.Create;
  if g.Get<>g.Item then
    Halt(2);
  g.Item.Free;
  g.Free;
end.
