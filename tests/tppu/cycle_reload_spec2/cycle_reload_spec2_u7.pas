unit cycle_reload_spec2_u7;

{$mode objfpc}
{$modeswitch advancedrecords}
interface
uses cycle_reload_spec2_u0;
type
  TA7 = record
    x: integer;
    function Get: integer;
    class function Make(v: integer): TA7; static;
  end;
implementation
function TA7.Get: integer;
begin
  result := x + 1;
end;

class function TA7.Make(v: integer): TA7;
begin
  result.x := v;
end;

function F7(x: integer): integer; overload;
{$ifdef COND}
{$endif}
begin
end;
end.
