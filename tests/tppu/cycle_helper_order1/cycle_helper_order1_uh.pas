unit cycle_helper_order1_uh;

{$mode objfpc}
interface
uses cycle_helper_order1_base;
type
  THX = class helper for TC
    function HX: integer;
  end;
implementation
function THX.HX: integer;
begin
  result := 1;
end;

end.
