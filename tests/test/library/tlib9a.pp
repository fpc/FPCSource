{ %target=linux }
{ %cpu=x86_64 }
{ %needlibrary }
{ %norun }
{ %neededafter }
{ %opt=-Aelf }

{ a position independent library, written by the internal ELF writer, whose
  read-only data holds addresses (the virtual method tables and type
  information of its classes); read by the program of tlib9b.pp, loaded by
  the program of tlib9c.pp }
library tlib9a;

{$mode objfpc}

type
  TShape = class
    function Area: double; virtual;
  end;

  TSquare = class(TShape)
    Side: double;
    function Area: double; override;
  end;

function TShape.Area: double;
begin
  Result:=0;
end;

function TSquare.Area: double;
begin
  Result:=Side*Side;
end;

function SquareArea(side: double): double;
var
  s: TShape;
begin
  s:=TSquare.Create;
  TSquare(s).Side:=side;
  Result:=s.Area;
  s.Free;
end;

function SquareVmt: pointer;
begin
  Result:=pointer(TSquare);
end;

exports
  SquareArea,
  SquareVmt;

end.
