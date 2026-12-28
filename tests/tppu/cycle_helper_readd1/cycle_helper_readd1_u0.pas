unit cycle_helper_readd1_u0;

{$mode objfpc}
interface
type
  TC0 = class(TObject)
    fp0: integer;
    procedure PM0;
  public
    fb0: integer;
    function Get0: integer; virtual;
    function St0(x: integer): integer;
  end;
  generic TK0<T: TObject> = class
    function Id(x: integer): integer;
  end;
  TH0 = class helper for TC0
    function HH: integer;
  end;
implementation
uses cycle_helper_readd1_u1, cycle_helper_readd1_u4;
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

generic function TK0<T>.Id(x: integer): integer;
begin
  result := x + 1;
end;

function TH0.HH: integer;
begin
  result := fb0 + 1;
end;

function F0(x: integer): integer; overload;
{$ifdef COND}
{$else}
begin
  result := result + specialize GF4<integer>(x);
end;
end.
