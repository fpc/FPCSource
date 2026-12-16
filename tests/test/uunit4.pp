unit uunit4;

{$mode objfpc}

interface

type
  TRec4 = record
    x: longint;
  end;

generic function GenFunc<T>(a: T): T;

implementation

uses
  tunit4;

generic function GenFunc<T>(a: T): T;

  function Nested(b: T): T;
  begin
    Result:=b;
  end;

begin
  Result:=Nested(a);
end;

end.
