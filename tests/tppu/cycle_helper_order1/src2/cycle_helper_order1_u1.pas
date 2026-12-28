unit cycle_helper_order1_u1;

{$mode objfpc}
interface
uses cycle_helper_order1_u0, cycle_helper_order1_uh;
function F1(x: integer): integer; overload;
function F1(x: integer; y: integer): integer; overload;
implementation
uses cycle_helper_order1_base, cycle_helper_order1_u6;
function F1(x: integer): integer;
var
  c: TC;
begin
  c := TC.Create;
  result := c.HX;
  c.Free;
end;

function F1(x: integer; y: integer): integer;
begin
  result := x + y;
end;

end.
