{ %OPT=-Sew }
{ A local or global interface variable carrying System.UnsafeAttribute is not
  reference counted: storing into it, clearing it and leaving its routine
  leave the object's count alone, also for each of several names after one
  attribute list, an initialised global and a threadvar, and an exception
  raised past it releases nothing. A local record or static array carrying
  the attribute is counted as without it, and so are interfaces read from
  such a variable. A function result stored into it is not kept by it. }
program tunsafe7;

{$mode delphi}
{$modeswitch prefixedattributes}

uses
  uunsafe7;

type
  IPing = interface
    ['{4D1E3F20-7A8B-4C9D-AE0F-1B2C3D4E5F60}']
    function Ping: LongInt;
  end;

  TObj = class(TInterfacedObject, IPing)
    destructor Destroy; override;
    function Ping: LongInt;
  end;

  TPair = record
    A: IPing;
    B: LongInt;
  end;

  TMarkAttribute = class(TCustomAttribute)
    constructor Create;
  end;

var
  gDestroyed: LongInt = 0;
  gFailed: Boolean = False;
  [Unsafe] gLoose: IPing = nil;
  [Unsafe] gOne, gTwo: IPing;
  [TMark] gMarked: IPing;
  { left assigned for the program's finalization, which must release the
    reference once, through the strong one: uunsafe7 checks it }
  gEndStrong: IInterface;
  [Unsafe] gEndLoose: IInterface;

threadvar
  [Unsafe] tLoose: IPing;
  [Unsafe] tEndLoose: IInterface;

constructor TMarkAttribute.Create;
begin
end;

destructor TObj.Destroy;
begin
  Inc(gDestroyed);
  inherited;
end;

function TObj.Ping: LongInt;
begin
  Result := 42;
end;

procedure Check(aRow: LongInt; aActual, aExpected: LongInt);
begin
  if aActual <> aExpected then
    begin
      Writeln('row ', aRow, ': got ', aActual, ', expected ', aExpected);
      gFailed := True;
    end;
end;

function NewPing: IPing;
begin
  Result := TObj.Create;
end;

procedure Locals;
var
  lObj: TObj;
  lKeep: IPing;
  [Unsafe] lOne, lTwo: IPing;
  [Unsafe] lPair: TPair;
  [Unsafe] lArr: array[0..1] of IPing;
  lRead: IPing;
begin
  lObj := TObj.Create;
  lKeep := lObj;
  Check(1, lObj.RefCount, 1);
  lOne := lObj;
  Check(2, lObj.RefCount, 1);
  lTwo := lOne;
  Check(3, lObj.RefCount, 1);
  Check(4, lTwo.Ping, 42);
  lPair.A := lObj;
  Check(5, lObj.RefCount, 2);
  lArr[1] := lObj;
  Check(6, lObj.RefCount, 3);
  lRead := lOne;
  Check(7, lObj.RefCount, 4);
  lRead := nil;
  lOne := nil;
  Check(8, lObj.RefCount, 3);
  lKeep := nil;
  { the local record and static array hold it, counted, until the routine ends }
  Check(9, lObj.RefCount, 2);
  Check(10, gDestroyed, 0);
end;

procedure LeavesUnsafeLocal(aObj: TObj);
var
  [Unsafe] lRef: IPing;
begin
  lRef := aObj;
  Check(11, aObj.RefCount, 1);
end;

procedure ResultIntoLocal;
var
  [Unsafe] lRes: IPing;
begin
  { the result's temporary releases the object at the end of the routine,
    as in Delphi, not the unsafe variable }
  lRes := NewPing;
  Check(12, gDestroyed, 2);
end;

procedure RaisesPastUnsafeLocal(aObj: TObj);
var
  [Unsafe] lRef: IPing;
begin
  lRef := aObj;
  raise TObject.Create;
end;

procedure Globals;
var
  lObj: TObj;
  lKeep: IPing;
begin
  lObj := TObj.Create;
  lKeep := lObj;
  gLoose := lObj;
  Check(13, lObj.RefCount, 1);
  gOne := lObj;
  gTwo := gOne;
  Check(14, lObj.RefCount, 1);
  tLoose := lObj;
  Check(15, lObj.RefCount, 1);
  gMarked := lObj;
  Check(16, lObj.RefCount, 2);
  gMarked := nil;
  gLoose := nil;
  Check(17, lObj.RefCount, 1);
  lKeep := nil;
  Check(18, gDestroyed, 4);
  gOne := nil;
  gTwo := nil;
  tLoose := nil;
end;

var
  gObj: TObj;
  gKeep: IPing;
begin
  Locals;
  Check(24, gDestroyed, 1);
  gObj := TObj.Create;
  gKeep := gObj;
  LeavesUnsafeLocal(gObj);
  Check(19, gObj.RefCount, 1);
  gKeep := nil;
  Check(20, gDestroyed, 2);
  ResultIntoLocal;
  Check(21, gDestroyed, 3);
  Globals;
  gObj := TObj.Create;
  gKeep := gObj;
  try
    RaisesPastUnsafeLocal(gObj);
  except
  end;
  Check(22, gObj.RefCount, 1);
  gKeep := nil;
  Check(23, gDestroyed, 5);
  gEndStrong := uCounter;
  gEndLoose := gEndStrong;
  tEndLoose := gEndStrong;
  Check(25, uCounter.Held, 1);
  if gFailed then
    Halt(1);
  Writeln('ok');
end.
