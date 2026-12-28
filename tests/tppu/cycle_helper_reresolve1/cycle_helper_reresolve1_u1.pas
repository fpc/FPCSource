unit cycle_helper_reresolve1_u1;

{$mode objfpc}
interface
uses cycle_helper_reresolve1_u0;
type
  generic TG1<T> = class
    v: T;
    function Id(x: T): T;
  end;
implementation
generic function TG1<T>.Id(x: T): T;
begin
  v := x;
  result := T(1);
  result := v;
end;

function F1(x: integer): integer; overload;
begin
end;
end.
