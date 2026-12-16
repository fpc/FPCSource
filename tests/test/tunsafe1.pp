{ An interface reference in a field carrying System.UnsafeAttribute is not
  reference counted: storing into it, clearing it, the destruction of its
  class instance, the copy, the growth in a dynamic array and the
  finalization of its record leave the object's count alone. The elements
  of a static array field likewise; those of a dynamic array field, a
  string field and Finalize of the reference itself are as without the
  attribute. }
program tunsafe1;

{$mode delphi}
{$modeswitch prefixedattributes}

type
  IPing = interface
    ['{2B9C1D0E-5F6A-4B7C-8D9E-0A1B2C3D4E5F}']
    function Ping: LongInt;
  end;

  TObj = class(TInterfacedObject, IPing)
    function Ping: LongInt;
  end;

  TPings = array of IPing;
  TTwoPings = array[0..1] of IPing;

  TMarkAttribute = class(TCustomAttribute)
    constructor Create;
  end;

  THolder = class
  public
    Strong: IPing;
    [Unsafe] Loose: IPing;
    [Unsafe] Fixed: TTwoPings;
    [Unsafe] Grid: array[0..1, 0..2] of IPing;
    [Unsafe] Dyn: TPings;
    [Unsafe] Text: AnsiString;
    [Unsafe] First, Second: IPing;
    [TMark] Marked: IPing;
    [Weak] Faint: IPing;
    [TMark, Unsafe] Both: IPing;
  private
    [Unsafe] FBacking: IPing;
  public
    property Backed: IPing read FBacking write FBacking;
    procedure SetLoose(const aValue: IPing);
  end;

  TChild = class(THolder)
    procedure SetInherited(const aValue: IPing);
  end;

  TRec = record
    [Unsafe] Loose: IPing;
    Tail: IPing;
  end;

  TOnlyUnsafe = record
    [Unsafe] Loose: IPing;
    Number: LongInt;
  end;

  { its last field asks whether the record is managed while the attribute
    of the first is not bound yet }
  TAskedEarly = record
    [Unsafe] Loose: IPing;
    Callback: function: TAskedEarly;
  end;

  TGen<T> = class
    [Unsafe] Loose: IPing;
    Value: T;
  end;

var
  gObj: TObj;
  gErrors: LongInt = 0;

function TObj.Ping: LongInt;
begin
  Result := 42;
end;

constructor TMarkAttribute.Create;
begin
end;

procedure THolder.SetLoose(const aValue: IPing);
begin
  Loose := aValue;
end;

procedure TChild.SetInherited(const aValue: IPing);
begin
  Loose := aValue;
end;

procedure Check(aRow: LongInt; aGot, aWant: LongInt);
begin
  if aGot <> aWant then
    begin
      Writeln('row ', aRow, ': got ', aGot, ', expected ', aWant);
      Inc(gErrors);
    end;
end;

function Give: IPing;
begin
  Result := gObj;
end;

procedure FromResult(aHolder: THolder);
begin
  aHolder.Loose := Give;
end;

procedure TakePointer(var aPointer: Pointer);
begin
  aPointer := nil;
end;

procedure FromAs(aHolder: THolder);
begin
  aHolder.Loose := aHolder.Backed as IPing;
end;

procedure ClassFields;
var
  lHolder: THolder;
  lChild: TChild;
  lKeep: IPing;
  lTwo: TTwoPings;
  lText: AnsiString;
begin
  lHolder := THolder.Create;
  lHolder.Loose := gObj;
  Check(1, gObj.RefCount, 1);
  Check(2, lHolder.Loose.Ping, 42);
  lKeep := lHolder.Loose;
  Check(3, gObj.RefCount, 2);
  lKeep := nil;
  Check(4, gObj.RefCount, 1);
  lHolder.Loose := nil;
  Check(5, gObj.RefCount, 1);
  { from a class instance, from an ordinary field, through a method and "with" }
  lHolder.Loose := TObj(gObj);
  Check(6, gObj.RefCount, 1);
  lHolder.Strong := gObj;
  Check(7, gObj.RefCount, 2);
  lHolder.Loose := lHolder.Strong;
  Check(8, gObj.RefCount, 2);
  lHolder.Strong := lHolder.Loose;
  Check(9, gObj.RefCount, 2);
  lHolder.Strong := nil;
  Check(10, gObj.RefCount, 1);
  lHolder.Loose := nil;
  lHolder.SetLoose(gObj);
  Check(11, gObj.RefCount, 1);
  with lHolder do
    Loose := nil;
  Check(12, gObj.RefCount, 1);
  Check(13, Ord(lHolder.Loose = nil), 1);
  { a function's result: its temporary counts, the field does not }
  FromResult(lHolder);
  Check(14, gObj.RefCount, 1);
  Check(15, Ord(Pointer(lHolder.Loose) = Pointer(IPing(gObj))), 1);
  { one attribute list before two names }
  lHolder.First := gObj;
  lHolder.Second := gObj;
  Check(16, gObj.RefCount, 1);
  { a static array: its elements, and the array as a whole }
  lHolder.Fixed[0] := gObj;
  lHolder.Fixed[1] := gObj;
  Check(17, gObj.RefCount, 1);
  lHolder.Fixed[0] := nil;
  Check(18, gObj.RefCount, 1);
  lTwo[0] := gObj;
  lTwo[1] := nil;
  Check(19, gObj.RefCount, 2);
  lHolder.Fixed := lTwo;
  Check(20, gObj.RefCount, 2);
  lTwo[0] := nil;
  Check(21, gObj.RefCount, 1);
  { two dimensions: an element, and a row as a whole }
  lHolder.Grid[1, 2] := gObj;
  lHolder.Grid[0][1] := gObj;
  Check(33, gObj.RefCount, 1);
  lHolder.Grid[0] := lHolder.Grid[1];
  Check(34, gObj.RefCount, 1);
  Check(35, Ord(Pointer(lHolder.Grid[0, 2]) = Pointer(lHolder.Grid[1, 2])), 1);
  { another attribute does not make a field unsafe; Weak does not count
    either (tweak1); Unsafe among others does }
  lHolder.Marked := gObj;
  Check(36, gObj.RefCount, 2);
  lHolder.Faint := gObj;
  Check(37, gObj.RefCount, 2);
  lHolder.Both := gObj;
  Check(38, gObj.RefCount, 2);
  lHolder.Marked := nil;
  lHolder.Faint := nil;
  Check(25, gObj.RefCount, 1);
  { through a property that reads and writes the field, and from "as" }
  lHolder.Backed := gObj;
  Check(26, gObj.RefCount, 1);
  lKeep := lHolder.Backed;
  Check(63, gObj.RefCount, 2);
  lKeep := nil;
  lHolder.Loose := nil;
  FromAs(lHolder);
  Check(64, gObj.RefCount, 1);
  Check(66, Ord(lHolder.Loose <> nil), 1);
  { a cast that keeps the location is the field still }
  IInterface(lHolder.Loose) := nil;
  Check(65, gObj.RefCount, 1);
  Check(67, Ord(lHolder.Loose = nil), 1);
  { a var parameter that is not managed takes the field through a cast }
  lHolder.Loose := gObj;
  TakePointer(Pointer(lHolder.Loose));
  Check(68, gObj.RefCount, 1);
  Check(70, Ord(lHolder.Loose = nil), 1);
  { as without the attribute: a dynamic array's elements, a string }
  SetLength(lHolder.Dyn, 2);
  lHolder.Dyn[0] := gObj;
  Check(22, gObj.RefCount, 2);
  lHolder.Dyn := nil;
  Check(23, gObj.RefCount, 1);
  lText := 'a';
  lText := lText + 'b';
  lHolder.Text := lText;
  Check(24, StringRefCount(lText), 2);
  { Finalize of the reference releases it, as for any reference of its type }
  lHolder.Loose := gObj;
  gObj._AddRef;
  Finalize(lHolder.Loose);
  Check(27, gObj.RefCount, 1);
  Check(28, Ord(lHolder.Loose = nil), 1);
  { the instance's destruction releases the ordinary field only }
  lHolder.Loose := gObj;
  lHolder.Fixed[1] := gObj;
  lHolder.Strong := gObj;
  Check(29, gObj.RefCount, 2);
  lHolder.Free;
  Check(30, gObj.RefCount, 1);
  { an inherited field }
  lChild := TChild.Create;
  lChild.SetInherited(gObj);
  lChild.Loose := gObj;
  Check(31, gObj.RefCount, 1);
  lChild.Free;
  Check(32, gObj.RefCount, 1);
end;

function ByValue(aRec: TRec): TRec;
begin
  Result := aRec;
end;

{ a record by value and as a function's result }
procedure RecordCalls;
var
  lRec, lCopy: TRec;
begin
  lRec.Loose := gObj;
  lRec.Tail := gObj;
  lCopy := ByValue(lRec);
  Check(56, Ord(Pointer(lCopy.Loose) = Pointer(lRec.Loose)), 1);
  Check(57, Ord(Pointer(lCopy.Tail) = Pointer(lRec.Tail)), 1);
end;

procedure Records;
var
  lRec, lCopy: TRec;
  lArr, lShared: array of TRec;
  lOnly, lOnlyCopy: TOnlyUnsafe;
begin
  lRec.Loose := gObj;
  Check(40, gObj.RefCount, 1);
  lRec.Tail := gObj;
  Check(41, gObj.RefCount, 2);
  lCopy := lRec;
  Check(42, gObj.RefCount, 3);
  Check(43, Ord(Pointer(lCopy.Loose) = Pointer(lRec.Loose)), 1);
  SetLength(lArr, 1);
  lArr[0] := lRec;
  SetLength(lArr, 200);
  Check(44, gObj.RefCount, 4);
  Check(45, Ord(Pointer(lArr[0].Loose) = Pointer(lRec.Loose)), 1);
  { a shared array is copied when it grows }
  lShared := lArr;
  SetLength(lArr, 300);
  Check(53, gObj.RefCount, 5);
  lShared := nil;
  Check(54, gObj.RefCount, 4);
  lArr := nil;
  Check(46, gObj.RefCount, 3);
  Finalize(lCopy);
  Check(47, gObj.RefCount, 2);
  lRec := Default(TRec);
  Check(48, gObj.RefCount, 1);
  { a record whose only interface is unsafe is not a managed type }
  Check(49, Ord(IsManagedType(TOnlyUnsafe)), 0);
  Check(50, Ord(IsManagedType(TRec)), 1);
  Check(55, Ord(IsManagedType(TAskedEarly)), 0);
  lOnly.Loose := gObj;
  lOnly.Number := 7;
  lOnlyCopy := lOnly;
  Check(51, gObj.RefCount, 1);
  Check(52, lOnlyCopy.Loose.Ping + lOnlyCopy.Number, 49);
end;

procedure Generics;
var
  lGen: TGen<IPing>;
begin
  lGen := TGen<IPing>.Create;
  lGen.Loose := gObj;
  Check(60, gObj.RefCount, 1);
  lGen.Value := gObj;
  Check(61, gObj.RefCount, 2);
  lGen.Free;
  Check(62, gObj.RefCount, 1);
end;

begin
  gObj := TObj.Create;
  gObj._AddRef;
  ClassFields;
  Check(39, gObj.RefCount, 1);
  Records;
  Check(59, gObj.RefCount, 1);
  RecordCalls;
  Check(58, gObj.RefCount, 1);
  Generics;
  Check(69, gObj.RefCount, 1);
  gObj._Release;
  if gErrors <> 0 then
    Halt(1);
  Writeln('ok');
end.
