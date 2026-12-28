unit cycle_errreload1_u1;

{$mode objfpc}
interface
uses cycle_errreload1_u0;
type
  TC1 = class(TObject)
    fp1: integer;
    procedure PM1;
    function Get1: integer; virtual;
    function St1(x: integer): integer;
  end;
implementation
uses cycle_errreload1_u3, cycle_errreload1_u5, cycle_errreload1_u7, cycle_errreload1_u0;
procedure TC1.PM1;
begin
  fp1 := 1;
end;

function TC1.Get1: integer;
begin
  result := 1 + fp1;
end;

function TC1.St1(x: integer): integer;
begin
  PM1;
  result := x + 1;
end;

function F1(x: integer): integer; overload;
var
  c: TC7;
  o: specialize TG7<integer>;
  qi: IQ0;
  tn: TNT7;
  ko: specialize TK3<TObject>;
begin
end;
end.
