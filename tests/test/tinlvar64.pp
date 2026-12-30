{ inline variables of the type parameter T in generic routines and methods, mode delphi:
  explicit type, inferred type, initial value, composite types, for loops, managed types and
  capturing. See tinlvar63 for mode objfpc }
program tinlvar64;

{$mode delphi}
{$modeswitch inlinevars}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences}

uses
  TypInfo;

type
  TEnum = (eA, eB, eC, eD);
  TIntArray = array of Integer;

  TPoint3 = record
    X, Y, Z: Integer;
  end;

  { counts its living instances }
  TCounted = class(TInterfacedObject)
    constructor Create;
    destructor Destroy; override;
  end;

  TFunc<T> = reference to function: T;

  TBox<T> = class
    FValue: T;
    function Swap(const aValue: T): T;
    class function Last(const aValues: array of T): T; static;
  end;

var
  Living: Integer = 0;

procedure Check(aCode: Integer; aOk: Boolean);
begin
  if not aOk then
    begin
      Writeln('check ', aCode, ' failed');
      Halt(aCode);
    end;
end;

constructor TCounted.Create;
begin
  inherited Create;
  Inc(Living);
end;

destructor TCounted.Destroy;
begin
  Dec(Living);
  inherited Destroy;
end;

{ explicit type, assigned later }
function CopyExplicit<T>(const aValue: T): T;
begin
  var V: T;
  V := aValue;
  Check(1, TypeInfo(V) = TypeInfo(T));
  Check(2, SizeOf(V) = SizeOf(T));
  Result := V;
end;

{ explicit type and initial value }
function CopyInit<T>(const aValue: T): T;
begin
  var V: T := aValue;
  Check(3, TypeInfo(V) = TypeInfo(T));
  Result := V;
end;

{ inferred type }
function CopyInferred<T>(const aValue: T): T;
begin
  var V := aValue;
  Check(4, TypeInfo(V) = TypeInfo(T));
  Check(5, SizeOf(V) = SizeOf(T));
  var W := Default(T);
  Check(6, TypeInfo(W) = TypeInfo(T));
  W := V;
  Result := W;
end;

{ read-only variable }
function CopyConst<T>(const aValue: T): T;
begin
  const C: T = aValue;
  const D = C;
  Check(7, TypeInfo(D) = TypeInfo(T));
  Result := D;
end;

{ same name in sibling blocks, with T and with another type }
procedure Exchange<T>(var A, B: T);
begin
  begin
    var Tmp: Integer := 3;
    Check(8, Tmp = 3);
  end;
  begin
    var Tmp: T := A;
    A := B;
    B := Tmp;
  end;
end;

{ types composed of T }
function Composite<T>(const A, B: T): T;
begin
  var Dyn: array of T;
  Check(9, Length(Dyn) = 0);
  SetLength(Dyn, 2);
  Dyn[0] := A;
  Dyn[1] := B;
  var Stat: array[0..1] of T;
  Stat[0] := Dyn[1];
  Stat[1] := Dyn[0];
  Check(10, SizeOf(Stat) = 2 * SizeOf(T));
  var P: ^T := @Stat[0];
  Result := P^;
end;

{ for loops with a counter of type T }
function CountUp<T>(const aFirst, aLast: T): Integer;
begin
  Result := 0;
  for var I: T := aFirst to aLast do
    begin
      Check(11, TypeInfo(I) = TypeInfo(T));
      Result := Result * 10 + Ord(I);
    end;
end;

function CountDown<T>(const aFirst, aLast: T): Integer;
begin
  Result := 0;
  for var I := aLast downto aFirst do
    begin
      Check(12, TypeInfo(I) = TypeInfo(T));
      Result := Result * 10 + Ord(I);
    end;
end;

function LastOf<T>(const aValues: array of T): T;
begin
  Result := Default(T);
  for var X: T in aValues do
    Result := X;
end;

{ a managed variable is empty at each pass and released at the end of its block }
procedure ManagedLoop<T>(const aValue: T);
begin
  for var I := 1 to 3 do
    begin
      var V: T;
      Check(13, Pointer(V) = nil);
      V := aValue;
      Check(14, Pointer(V) = Pointer(aValue));
    end;
end;

procedure ReleaseAtBlockEnd<T>;
begin
  begin
    var V: T := TCounted.Create;
    Check(15, Living = 1);
    Check(16, V <> nil);
  end;
  Check(17, Living = 0);
end;

{ captured by an anonymous function }
function MakeFunc<T>(const aValue: T): TFunc<T>;
begin
  var V: T := aValue;
  Result := function: T
    begin
      Result := V;
    end;
end;

function TBox<T>.Swap(const aValue: T): T;
begin
  var Old: T := FValue;
  FValue := aValue;
  Result := Old;
end;

class function TBox<T>.Last(const aValues: array of T): T;
begin
  Result := Default(T);
  for var I := Low(aValues) to High(aValues) do
    begin
      var V := aValues[I];
      Result := V;
    end;
end;

procedure TestCopies;
var
  P: TPoint3;
  A: TIntArray;
  Intf: IInterface;
begin
  Check(20, CopyExplicit<Integer>(-5) = -5);
  Check(21, CopyInit<Integer>(-5) = -5);
  Check(22, CopyInferred<Integer>(-5) = -5);
  Check(23, CopyConst<Integer>(-5) = -5);

  Check(24, CopyExplicit<Byte>(200) = 200);
  Check(25, CopyInit<Byte>(200) = 200);
  Check(26, CopyInferred<Byte>(200) = 200);
  Check(27, CopyConst<Byte>(200) = 200);

  Check(28, CopyExplicit<string>('abc') = 'abc');
  Check(29, CopyInit<string>('abc') = 'abc');
  Check(30, CopyInferred<string>('abc') = 'abc');
  Check(31, CopyConst<string>('abc') = 'abc');

  Check(32, CopyExplicit<ShortString>('abc') = 'abc');
  Check(33, CopyInferred<ShortString>('abc') = 'abc');

  { an inferred variable keeps T, it does not become a larger float }
  Check(34, CopyInferred<Single>(1.5) = 1.5);
  Check(35, CopyInferred<Double>(1.5) = 1.5);

  P.X := 1;
  P.Y := 2;
  P.Z := 3;
  Check(36, CopyExplicit<TPoint3>(P).Z = 3);
  Check(37, CopyInit<TPoint3>(P).Y = 2);
  Check(38, CopyInferred<TPoint3>(P).X = 1);
  Check(39, CopyConst<TPoint3>(P).Z = 3);

  A := TIntArray.Create(4, 5, 6);
  Check(40, Pointer(CopyExplicit<TIntArray>(A)) = Pointer(A));
  Check(41, Pointer(CopyInit<TIntArray>(A)) = Pointer(A));
  Check(42, Pointer(CopyInferred<TIntArray>(A)) = Pointer(A));
  Check(43, Pointer(CopyConst<TIntArray>(A)) = Pointer(A));

  Intf := TCounted.Create;
  Check(44, CopyExplicit<IInterface>(Intf) = Intf);
  Check(45, CopyInit<IInterface>(Intf) = Intf);
  Check(46, CopyInferred<IInterface>(Intf) = Intf);
  Check(47, CopyConst<IInterface>(Intf) = Intf);
  Check(48, Living = 1);
end;

procedure TestOthers;
var
  I, J: Integer;
  S, U: string;
begin
  I := 1;
  J := 2;
  Exchange<Integer>(I, J);
  Check(60, (I = 2) and (J = 1));
  S := 'a';
  U := 'b';
  Exchange<string>(S, U);
  Check(61, (S = 'b') and (U = 'a'));

  Check(62, Composite<Integer>(7, 8) = 8);
  Check(63, Composite<string>('x', 'y') = 'y');

  Check(64, CountUp<Integer>(1, 3) = 123);
  Check(65, CountUp<Byte>(253, 255) = 25300 + 2540 + 255);
  Check(66, CountUp<TEnum>(eB, eD) = 123);
  Check(67, CountDown<Integer>(1, 3) = 321);
  Check(68, CountDown<TEnum>(eB, eD) = 321);

  Check(69, LastOf<Integer>([1, 2, 9]) = 9);
  Check(70, LastOf<string>(['a', 'b']) = 'b');

  S := 'managed';
  UniqueString(S);
  ManagedLoop<string>(S);
  ManagedLoop<TIntArray>(TIntArray.Create(1, 2));
  ReleaseAtBlockEnd<IInterface>;
end;

procedure TestCapture;
var
  F, G: TFunc<Integer>;
  H: TFunc<string>;
begin
  F := MakeFunc<Integer>(11);
  G := MakeFunc<Integer>(12);
  H := MakeFunc<string>('cap');
  Check(80, F() = 11);
  Check(81, G() = 12);
  Check(82, H() = 'cap');
end;

procedure TestMethods;
var
  B: TBox<string>;
begin
  B := TBox<string>.Create;
  Check(90, B.Swap('one') = '');
  Check(91, B.Swap('two') = 'one');
  Check(92, B.FValue = 'two');
  B.Free;
  Check(93, TBox<Integer>.Last([3, 4, 5]) = 5);
  Check(94, TBox<string>.Last(['p', 'q']) = 'q');
end;

begin
  TestCopies;
  Check(50, Living = 0);
  TestOthers;
  TestCapture;
  TestMethods;
  Writeln('ok');
end.
