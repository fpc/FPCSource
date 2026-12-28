unit cycle_reload_dbg1_u3;

{$mode objfpc}
interface
type
  generic TG3<T> = class
    v: T;
    function Id(x: T): T;
  end;
implementation
uses cycle_reload_dbg1_u5;
generic function TG3<T>.Id(x: T): T;
begin
  v := x;
  result := T(1);
  result := v;
end;

function F3(x: integer): integer; overload;
begin
end;
end.
