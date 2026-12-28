unit cycle_reload_spec2_u4;

{$mode objfpc}
{$modeswitch advancedrecords}
interface
uses cycle_reload_spec2_u3;
type
  TA4 = record
    x: integer;
    function Get: integer;
    class function Make(v: integer): TA4; static;
  end;
implementation
function TA4.Get: integer;
begin
  result := x + 1;
end;

class function TA4.Make(v: integer): TA4;
begin
  result.x := v;
end;

function F4(x: integer): integer; overload;
begin
end;
end.
