{ %OPT=-O2 }
{ %norun }
{ for twhiledec1: a loop counting an interface variable of this unit, which a
  routine of this unit writes }
unit uwhiledec1;

{$mode objfpc}

interface

var
  gUK: longint;

function UnitGlobalByCall(n, at, limit: longint): longint;

implementation

procedure ZeroUK;
begin
  gUK:=0;
end;

function UnitGlobalByCall(n, at, limit: longint): longint;
begin
  result:=0;
  gUK:=n;
  while gUK>0 do
    begin
      inc(result);
      if result>limit then
        break;
      if gUK=at then
        ZeroUK;
      dec(gUK);
    end;
end;

end.
