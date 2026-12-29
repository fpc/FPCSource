{ %cpu=riscv32 }
{ %opt=-Cprv32ec }

{ A cpu type with 16 registers and no -Ca selects the ilp32e ABI, which
  passes the arguments after the sixth on the stack instead of in x16 and
  x17. }

unit trvilp32e2;

interface

{$ifndef FPC_ABI_ILP32E}
  {$error -Cprv32ec without -Ca must select the ilp32e ABI}
{$endif}

function Sum8(a, b, c, d, e, f, g, h: longint): longint;
function CallSum8: longint;

implementation

function Sum8(a, b, c, d, e, f, g, h: longint): longint;
begin
  Sum8:=a+b+c+d+e+f+g+h;
end;

function CallSum8: longint;
begin
  CallSum8:=Sum8(1,2,3,4,5,6,7,8);
end;

end.
