unit cycle_helper_reresolve1_u2;

{$mode objfpc}
interface
type
  TC2 = class(TObject)
    fp2: integer;
    procedure PM2;
    function Get2: integer; virtual;
    function St2(x: integer): integer;
  end;
implementation
procedure TC2.PM2;
begin
  fp2 := 1;
end;

function TC2.Get2: integer;
begin
  result := 1 + fp2;
end;

function TC2.St2(x: integer): integer;
begin
  PM2;
  result := x + 1;
end;

end.
