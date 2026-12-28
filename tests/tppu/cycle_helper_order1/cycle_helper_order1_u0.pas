unit cycle_helper_order1_u0;

{$mode objfpc}
interface
uses cycle_helper_order1_base;
type
  TH0 = class helper for TC
    function H0: integer;
  end;
implementation
uses cycle_helper_order1_u1;
function TH0.H0: integer;
begin
  result := 1;
end;

end.
