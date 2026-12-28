unit cycle_errinline1_u0;

{$mode objfpc}
interface
type
  generic TK0<T: TObject> = class
    function Id(x: integer): integer;
  end;
function I0(x: integer): integer; inline;
implementation
uses cycle_errinline1_u1, cycle_errinline1_u2;
generic function TK0<T>.Id(x: integer): integer;
begin
  result := x + 1;
end;

function F0(x: integer): integer; overload;
var
  qi: IQ2;
  ko: specialize TK1<TObject>;
  no: specialize TK1<specialize TK1<TObject>>;
begin
end;
function I0(x: integer): integer;
begin
  nosuchident := 1;
  result := x * 1;
end;

end.
