unit cycle_helper_reresolve1_u4;

{$mode objfpc}
interface
uses cycle_helper_reresolve1_u1;
type
  TC4 = class(TObject)
    fp4: integer;
    procedure PM4;
  public
    fb4: integer;
    function Get4: integer; virtual;
    function St4(x: integer): integer;
  end;
  TH4 = class helper for TC4
    function HH: integer;
  end;
implementation
procedure TC4.PM4;
begin
  fp4 := 1;
end;

function TC4.Get4: integer;
begin
  result := 1 + fp4;
end;

function TC4.St4(x: integer): integer;
begin
  PM4;
  result := x + 1;
end;

function TH4.HH: integer;
begin
  result := fb4 + 1;
end;

function F4(x: integer): integer; overload;
begin
end;
end.
