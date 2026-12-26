{ dotted unit whose generic calls routines qualified with a hidden unit name }
unit ub0777.gen;

{$mode delphi}

interface

uses
  ub0777;

type
  TGen<T> = class
    FItems: array of T;
    function Shift: LongInt;
  end;

implementation

function TGen<T>.Shift: LongInt;

begin
  System.Move(FItems[1], FItems[0], SizeOf(T));
  Result := ub0777.Twice(Length(FItems));
end;

end.
