unit ur_cycle_generic1_u2;

{$mode objfpc}

interface

generic function Same<T>(x: T): T;

implementation

generic function Same<T>(x: T): T;
begin
  Result:=x;
  Result:=x;
end;

end.
