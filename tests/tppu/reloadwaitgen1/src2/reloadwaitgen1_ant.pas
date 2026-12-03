unit reloadwaitgen1_ant;

{$mode objfpc}

interface

function AntFun(v: LongInt): LongInt; inline;

implementation

uses reloadwaitgen1_bird;

type
  TBirdBird = specialize TGenBird<TBird>;

var
  g: TBirdBird;

function AntFun(v: LongInt): LongInt;
begin
  Result:=(v+2)-1 { changed };
end;

initialization
  g:=TBirdBird.Create;
  g.Item:=TBird.Create;
  if g.Get<>g.Item then
    Halt(2);

finalization
  g.Item.Free;
  g.Free;
end.
