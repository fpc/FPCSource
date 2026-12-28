unit cycle_generic_wait1_u2;
{$mode objfpc}
interface
uses cycle_generic_wait1_u0;
type
  generic TG2<T> = class
    function Id(x: T): T;
  end;
implementation
uses cycle_generic_wait1_u5, cycle_generic_wait1_u18;
generic function TG2<T>.Id(x: T): T;
begin
  result := x;
end;

end.
