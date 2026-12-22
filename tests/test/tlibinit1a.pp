{ %target=linux }
{ %skiptarget=$nosharedlib }
{ %norun }

{ The library half of tlibinit1b: the initialization of its unit, its own block
  and its unit's finalization run. }

library tlibinit1a;

uses
  ulibinit1;

var
  mainran, calls: longint;

function CheckStart: longint; cdecl;
  begin
    CheckStart:=100+10*unitran+mainran;
  end;

procedure TellStop(p: plongint); cdecl;
  begin
    stopflag:=p;
  end;

{ 1 for the first call since the library was loaded }
function CountCall: longint; cdecl;
  begin
    inc(calls);
    CountCall:=calls;
  end;

exports
  CheckStart,
  TellStop,
  CountCall;

begin
  inc(mainran,3);
end.
