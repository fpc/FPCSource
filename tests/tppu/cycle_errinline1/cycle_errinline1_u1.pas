unit cycle_errinline1_u1;

{$mode objfpc}
interface
type
  generic TK1<T: TObject> = class
    function Id(x: integer): integer;
  end;
implementation
uses cycle_errinline1_u2;
generic function TK1<T>.Id(x: integer): integer;
begin
  result := x + 1;
end;

end.
