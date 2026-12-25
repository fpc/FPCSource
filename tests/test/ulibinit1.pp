unit ulibinit1;

interface

var
  unitran: longint;
  stopflag: plongint;

implementation

initialization
  inc(unitran,7);
finalization
  if assigned(stopflag) then
    inc(stopflag^);
end.
