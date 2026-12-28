unit cycle_reload_spec2_u1;

{$mode objfpc}
interface
type
  generic TK1<T: TObject> = class
    function Id(x: integer): integer;
  end;
  IQ1 = interface
  end;
implementation
uses cycle_reload_spec2_u5, cycle_reload_spec2_u7;
generic function TK1<T>.Id(x: integer): integer;
begin
  result := x + 1;
end;

function F1(x: integer): integer; overload;
begin
end;
end.
