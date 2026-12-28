unit cycle_reload_spec2_u5;

{$mode objfpc}
interface
uses cycle_reload_spec2_u1, cycle_reload_spec2_u4;
type
  generic TG5<T> = class
    v: T;
    function Id(x: T): T;
  end;
var
  gv5: integer;
function F5(x: integer): integer; overload;
function D5(x: integer; y: integer = 1): integer;
implementation
uses cycle_reload_spec2_u2;
generic function TG5<T>.Id(x: T): T;
begin
  v := x;
  result := T(1);
  result := v;
end;

function F5(x: integer): integer; overload;
{$ifdef COND}
{$endif}
begin
  result := result + specialize GF2<integer>(x);
end;
function D5(x: integer; y: integer): integer;
begin
  result := x + y;
end;

end.
