unit cycle_reload_dbg1_u6;

{$mode objfpc}
interface
uses cycle_reload_dbg1_u2;
type
  generic TG6<T> = class
    v: T;
    function Id(x: T): T;
  end;
implementation
generic function TG6<T>.Id(x: T): T;
begin
  v := x;
  result := T(1);
  result := v;
end;

function F6(x: integer): integer; overload;
begin
end;
end.
