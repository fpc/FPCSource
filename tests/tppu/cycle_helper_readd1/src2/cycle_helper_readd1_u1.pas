unit cycle_helper_readd1_u1;

{$mode objfpc}
interface
uses cycle_helper_readd1_u0;
type
  generic TK1<T: TObject> = class
    function Id(x: integer): integer;
  end;
var
  gv1: integer;
function F1(x: integer): integer; overload;
function F1(x: integer; y: integer): integer; overload;
implementation
uses cycle_helper_readd1_u4;
generic function TK1<T>.Id(x: integer): integer;
begin
  result := x + 1;
end;

function F1(x: integer): integer; overload;
{$ifdef COND}
{$else}
var
  c: TC0;
  qi: IQ4;
  ko: specialize TK4<TObject>;
  no: specialize TK0<specialize TK0<TObject>>;
begin
  c := TC0.Create;
  try
    result := result + c.HH;
  finally
    c.Free;
  end;
  no := specialize TK0<specialize TK0<TObject>>.Create;
  try
    result := result + no.Id(x);
  finally
    no.Free;
  end;
end;
function F1(x: integer; y: integer): integer;
begin
  result := x + y + 1;
end;

end.
