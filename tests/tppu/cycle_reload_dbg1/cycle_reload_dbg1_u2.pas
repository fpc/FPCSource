unit cycle_reload_dbg1_u2;

{$mode objfpc}
interface
uses cycle_reload_dbg1_u0, cycle_reload_dbg1_u1;
type
  generic TG2<T> = class
    v: T;
    function Id(x: T): T;
  end;
generic function GF2<T>(x: T): T;
implementation
generic function TG2<T>.Id(x: T): T;
begin
  v := x;
  result := T(1);
  result := v;
end;

generic function GF2<T>(x: T): T;
var
  c: integer;
begin
  c := 1;
  result := x;
end;

function F2(x: integer): integer; overload;
var
  c: TC0;
  qi: IQ1;
  tn: TNT0;
  no: specialize TK1<specialize TK0<TObject>>;
begin
  tn := TNT0.Create;
  try
    result := result + tn.N;
  finally
    tn.Free;
  end;
end;
end.
