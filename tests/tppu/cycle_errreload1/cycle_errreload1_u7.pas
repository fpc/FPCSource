unit cycle_errreload1_u7;

{$mode objfpc}
interface
uses cycle_errreload1_u1;
type
  TC7 = class(TC1)
    fp7: integer;
    procedure PM7;
    function Get7: integer; virtual;
    function St7(x: integer): integer;
  end;
  generic TG7<T> = class
    v: T;
    function Id(x: T): T;
  end;
  TNT7 = class
    type
      TInner = record
        a: integer;
      end;
    var f: TInner;
    function N: integer;
  end;
implementation
procedure TC7.PM7;
begin
  fp7 := 1;
end;

function TC7.Get7: integer;
begin
  result := 1 + fp7;
end;

function TC7.St7(x: integer): integer;
begin
  PM7;
  result := x + 1;
end;

generic function TG7<T>.Id(x: T): T;
begin
  v := x;
  result := T(1);
  result := v;
end;

function TNT7.N: integer;
begin
  f.a := 1;
  result := f.a;
end;

function F7(x: integer): integer; overload;
begin
end;
end.
