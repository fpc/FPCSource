unit cycle_reload_spec2_u3;

{$mode objfpc}
interface
type
  generic TG3<T> = class
    v: T;
    function Id(x: T): T;
  end;
generic function GF3<T>(x: T): T;
implementation
uses cycle_reload_spec2_u5;
generic function TG3<T>.Id(x: T): T;
begin
  v := x;
  result := T(1);
  result := v;
end;

generic function GF3<T>(x: T): T;
var
  c: integer;
begin
  c := 1;
  result := x;
end;

function F3(x: integer): integer; overload;
{$ifdef COND}
{$endif}
begin
end;
end.
