unit cycle_helper_extdefs1_u0;

{$mode objfpc}
interface
type
  TC0 = class(TObject)
    fp0: integer;
    procedure PM0;
    function Get0: integer; virtual;
    function St0(x: integer): integer;
  end;
implementation
uses cycle_helper_extdefs1_u3;
procedure TC0.PM0;
begin
  fp0 := 1;
end;

function TC0.Get0: integer;
begin
  result := 1 + fp0;
end;

function TC0.St0(x: integer): integer;
begin
  PM0;
  result := x + 1;
end;

end.
