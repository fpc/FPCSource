unit cycle_helper_extdefs1_u2;

{$mode objfpc}
interface
type
  TC2 = class(TObject)
    fp2: integer;
    procedure PM2;
  protected
    fb2: integer;
    function Get2: integer; virtual;
    function St2(x: integer): integer;
  end;
  TH2 = class helper for TC2
    function HH: integer;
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

function TH2.HH: integer;
begin
  result := fb2 + 1;
end;

function F2(x: integer): integer; overload;
begin
end;
end.
