unit cycle_helper_extdefs1_u3;

{$mode objfpc}
interface
uses cycle_helper_extdefs1_u0, cycle_helper_extdefs1_u2;
type
  TC3 = class(TC0)
    fp3: integer;
    procedure PM3;
  protected
    fb3: integer;
    function Get3: integer; virtual;
    function St3(x: integer): integer;
  end;
  TH3 = class helper for TC3
    function HH: integer;
  end;
implementation
uses cycle_helper_extdefs1_u1;
const IM3 = 2;
procedure TC3.PM3;
begin
  fp3 := 1;
end;

function TC3.Get3: integer;
begin
  result := 1 + fp3;
end;

function TC3.St3(x: integer): integer;
begin
  PM3;
  result := x + 1;
end;

function TH3.HH: integer;
begin
  result := fb3 + 1;
end;

function F3(x: integer): integer; overload;
var
  c: TC2;
  o: specialize TG1<integer>;
begin
end;
end.
