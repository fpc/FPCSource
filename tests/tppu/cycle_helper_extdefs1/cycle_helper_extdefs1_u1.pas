unit cycle_helper_extdefs1_u1;

{$mode objfpc}
interface
uses cycle_helper_extdefs1_u0;
type
  TC1 = class(TC0)
    fp1: integer;
    procedure PM1;
  protected
    fb1: integer;
    function Get1: integer; virtual;
    function St1(x: integer): integer;
  end;
  generic TG1<T> = class
    v: T;
    function Id(x: T): T;
  end;
  TH1 = class helper for TC1
    function HH: integer;
  end;
implementation
procedure TC1.PM1;
begin
  fp1 := 1;
end;

function TC1.Get1: integer;
begin
  result := 1 + fp1;
end;

function TC1.St1(x: integer): integer;
begin
  PM1;
  result := x + 1;
end;

generic function TG1<T>.Id(x: T): T;
begin
  v := x;
  result := T(1);
  result := v;
end;

function TH1.HH: integer;
begin
  result := fb1 + 1;
end;

function F1(x: integer): integer; overload;
begin
end;
end.
