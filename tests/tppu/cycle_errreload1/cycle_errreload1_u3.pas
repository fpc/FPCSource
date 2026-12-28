unit cycle_errreload1_u3;

{$mode objfpc}
interface
type
  generic TK3<T: TObject> = class
    function Id(x: integer): integer;
  end;
implementation
generic function TK3<T>.Id(x: integer): integer;
begin
  result := x + 1;
end;

function F3(x: integer): integer; overload;
begin
end;
end.
