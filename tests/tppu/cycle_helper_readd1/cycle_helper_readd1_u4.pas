unit cycle_helper_readd1_u4;

{$mode objfpc}
interface
type
  generic TK4<T: TObject> = class
    function Id(x: integer): integer;
  end;
  IQ4 = interface
  end;
generic function GF4<T>(x: T): T;
implementation
uses cycle_helper_readd1_u6;
generic function TK4<T>.Id(x: integer): integer;
begin
  result := x + 1;
end;

generic function GF4<T>(x: T): T;
var
  c: integer;
begin
  c := 1;
  result := x;
end;

function F4(x: integer): integer; overload;
{$ifdef COND}
{$endif}
begin
end;
end.
