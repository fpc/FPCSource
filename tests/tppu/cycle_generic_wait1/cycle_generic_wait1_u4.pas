unit cycle_generic_wait1_u4;
{$mode objfpc}
interface
uses cycle_generic_wait1_u0, cycle_generic_wait1_u2;
implementation
uses cycle_generic_wait1_u9;
procedure F4;
var
  o: specialize TG2<integer>;
  no: specialize TK9<TObject>;
begin
  o := specialize TG2<integer>.Create;
  o.Id(1);
end;
end.
