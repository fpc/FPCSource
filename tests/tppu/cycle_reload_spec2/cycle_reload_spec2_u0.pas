unit cycle_reload_spec2_u0;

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
  TNT0 = class
    type
      TInner = record
        a: integer;
      end;
    var f: TInner;
    function N: integer;
  end;
implementation
uses cycle_reload_spec2_u4, cycle_reload_spec2_u6;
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

function TNT0.N: integer;
begin
  f.a := 1;
  result := f.a;
end;

function F0(x: integer): integer; overload;
{$ifdef COND}
{$endif}
begin
end;
end.
