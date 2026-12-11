{ %RECOMPILE }
{ An [Unsafe] interface variable declared in another unit is not reference
  counted in the unit using it: the attribute is known from the unit's
  compiled interface, also when that is loaded from its file. }
program tunsafe8;

{$mode delphi}

uses
  uunsafe8;

type
  TObj = class(TInterfacedObject, IPing)
    function Ping: LongInt;
  end;

var
  gObj: TObj;
  gKeep: IPing;
  gErrors: LongInt = 0;

function TObj.Ping: LongInt;
begin
  Result := 42;
end;

procedure Check(aRow, aActual, aExpected: LongInt);
begin
  if aActual <> aExpected then
    begin
      Writeln('row ', aRow, ': got ', aActual, ', expected ', aExpected);
      Inc(gErrors);
    end;
end;

begin
  gObj := TObj.Create;
  gKeep := gObj;
  uLoose := gObj;
  Check(1, gObj.RefCount, 1);
  uLoose := nil;
  Check(2, gObj.RefCount, 1);
  SetHere(gObj);
  Check(3, gObj.RefCount, 1);
  Check(4, uLoose.Ping, 42);
  uStrong := gObj;
  Check(5, gObj.RefCount, 2);
  uStrong := nil;
  uLoose := nil;
  gKeep := nil;
  if gErrors <> 0 then
    Halt(1);
  Writeln('ok');
end.
