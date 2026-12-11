{ %RECOMPILE }
{ An [Unsafe] interface field declared in another unit is not reference
  counted in the unit using it: the attribute is known from the unit's
  compiled interface, also when that is loaded from its file. }
program tunsafe2;

{$mode delphi}

uses
  uunsafe2;

type
  TObj = class(TInterfacedObject, IPing)
    function Ping: LongInt;
  end;

var
  gObj: TObj;
  gErrors: LongInt = 0;

function TObj.Ping: LongInt;
begin
  Result := 42;
end;

procedure Check(aRow: LongInt; aGot, aWant: LongInt);
begin
  if aGot <> aWant then
    begin
      Writeln('row ', aRow, ': got ', aGot, ', expected ', aWant);
      Inc(gErrors);
    end;
end;

procedure Run;
var
  lHolder: THolder;
  lRec, lCopy: TRec;
begin
  lHolder := THolder.Create;
  lHolder.Loose := gObj;
  lHolder.Fixed[1] := gObj;
  Check(1, gObj.RefCount, 1);
  lHolder.Strong := gObj;
  Check(2, gObj.RefCount, 2);
  lHolder.Noted := gObj;
  Check(8, gObj.RefCount, 3);
  lHolder.Both := gObj;
  Check(9, gObj.RefCount, 3);
  lHolder.Free;
  Check(3, gObj.RefCount, 1);
  lRec.Loose := gObj;
  lCopy := lRec;
  Check(4, gObj.RefCount, 1);
  lRec.Tail := gObj;
  lCopy := lRec;
  Check(5, gObj.RefCount, 3);
  Check(6, Ord(IsManagedType(TOnlyUnsafe)), 0);
end;

begin
  gObj := TObj.Create;
  gObj._AddRef;
  Run;
  Check(7, gObj.RefCount, 1);
  gObj._Release;
  if gErrors <> 0 then
    Halt(1);
  Writeln('ok');
end.
