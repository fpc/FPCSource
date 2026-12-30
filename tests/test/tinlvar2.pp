{ inline variables: the types "var x := e" and "for var" infer, and the scope rules }
program tinlvar2;

{$mode delphi}
{$modeswitch inlinevars}
{$modeswitch implicitfunctionspecialization}

uses
  SysUtils, TypInfo;

type
  TEnum = (eA, eB, eC);
  TEnumSet = set of TEnum;
  TSub = 2..5;
  TProc = reference to procedure;
  TIntArr = array of Integer;
  TMyInt = type Integer;
  TMyWord = type Word;
  TBig = 0..100000;

const
  CCard = Cardinal(5);
  CMyInt = TMyInt(5);

var
  Global: Integer;
  GB: Byte = 1;
  GW: Word = 2;
  GC: Cardinal = 3;
  GI: Integer = 4;
  GI64: Int64 = 5;
  GS: ShortString = 'x';

function TI<T>(const aValue: T): PTypeInfo;
begin
  Result := TypeInfo(T);
end;

procedure Check(aOk: Boolean; aCode: Integer);
begin
  if not aOk then
    begin
      Writeln('check ', aCode, ' failed');
      Halt(aCode);
    end;
end;

procedure Constants;
begin
  var A := 5;
  Check(TI(A) = TypeInfo(Longint), 1);
  var B := 3000000000;
  Check(TI(B) = TypeInfo(Cardinal), 2);
  var C := 4294967296;
  Check(TI(C) = TypeInfo(Int64), 3);
  var D := Int64(5);
  Check(TI(D) = TypeInfo(Int64), 4);
  var E := Byte(5);
  Check(TI(E) = TypeInfo(Longint), 5);
  var F := TSub(3);
  Check(TI(F) = TypeInfo(Longint), 6);
  var G := -1;
  Check(TI(G) = TypeInfo(Longint), 7);
  var H := 1.5;
  Check(TI(H) = TypeInfo(Extended), 8);
  var I := 'abc';
  Check(TI(I) = TypeInfo(string), 9);
  var J := 'a';
  Check(TI(J) = TypeInfo(Char), 10);
  var K := True;
  Check(TI(K) = TypeInfo(Boolean), 11);
  var L := eB;
  Check(TI(L) = TypeInfo(TEnum), 12);
  var M := nil;
  Check(TI(M) = TypeInfo(Pointer), 13);
  var N := 18446744073709551615;
  Check(TI(N) = TypeInfo(UInt64), 14);
  var O := 'a' + 'b';
  Check(TI(O) = TypeInfo(string), 15);
  var P := WideChar('a');
  Check(TI(P) = TypeInfo(WideChar), 16);
  var Q := ShortString('a');
  Check(TI(Q) = TypeInfo(ShortString), 17);
end;

procedure Expressions;
begin
  var A := GB + GB;
  Check(TI(A) = TypeInfo(Longint), 21);
  var B := GW * 2;
  Check(TI(B) = TypeInfo(Longint), 22);
  var C := GC + 1;
  Check(TI(C) = TypeInfo(Cardinal), 23);
  var D := GC + GI;
  Check(TI(D) = TypeInfo(Int64), 24);
  var E := GI64 + 1;
  Check(TI(E) = TypeInfo(Int64), 25);
  var F := GI + GI;
  Check(TI(F) = TypeInfo(Longint), 26);
  var G := GB;
  Check(TI(G) = TypeInfo(Byte), 27);
  var H := -GB;
  Check(TI(H) = TypeInfo(Longint), 28);
  var I := GS;
  Check(TI(I) = TypeInfo(ShortString), 29);
  var J := 10 / 4;
  Check(J = 2.5, 30);
  var K := TObject;
  Check(K.ClassName = 'TObject', 31);
  var L := TObject.Create;
  Check(TI(L) = TypeInfo(TObject), 32);
  L.Free;
  var M := not GB;
  Check(TI(M) = TypeInfo(Byte), 33);
  var N := GB shl 1;
  Check(TI(N) = TypeInfo(Longint), 34);
end;

procedure Arrays;
begin
  var A := [1, 2, 3];
  Check((PTypeInfo(TI(A))^.Kind = tkDynArray) and (Length(A) = 3) and (A[2] = 3) and (SizeOf(A[0]) = SizeOf(Integer)), 41);
  var B := ['ab', 'c'];
  Check((Length(B) = 2) and (B[0] = 'ab') and (TI(B[1]) = TypeInfo(string)), 42);
  var C := [eA, eC];
  Check((Length(C) = 2) and (C[1] = eC), 43);
end;

procedure AnonymousFunction;
var
  Called: Integer;
begin
  Called := 0;
  var P := procedure begin Inc(Called) end;
  P();
  P();
  Check(Called = 2, 51);
  var F := function(aX: Integer): Integer begin Result := aX * 3 end;
  Check(F(4) = 12, 52);
  { an array constructor of anonymous functions: function references of the first one's
    signature }
  var A := [procedure begin Inc(Called) end, procedure begin Inc(Called, 10) end];
  A[0]();
  A[1]();
  Check((Length(A) = 2) and (Called = 13), 170);
  var B := [function(aX: Integer): Integer begin Result := aX + 1 end];
  Check(B[0](6) = 7, 171);
end;

procedure ForVar;
var
  Count: Integer;
  S: TEnumSet;
begin
  Count := 0;
  for var I := Byte(0) to 5 do
    begin
      Check(TI(I) = TypeInfo(Longint), 61);
      Inc(Count);
      Break;
    end;
  Check(Count = 1, 172);
  Count := 0;
  for var I := 0 to 3000000000 do
    begin
      Check(TI(I) = TypeInfo(Cardinal), 62);
      Inc(Count);
      Break;
    end;
  Check(Count = 1, 173);
  Count := 0;
  for var C in 'abc' do
    begin
      Check(TI(C) = TypeInfo(Char), 63);
      Inc(Count);
    end;
  Check(Count = 3, 64);
  Count := 0;
  for var X in [10, 20, 30] do
    begin
      Check(TI(X) = TypeInfo(Longint), 65);
      Inc(Count, X);
    end;
  Check(Count = 60, 66);
  { a literal of enum values, the elements and a range }
  Count := 0;
  for var E in [eA, eC] do
    begin
      Check(TI(E) = TypeInfo(TEnum), 191);
      Inc(Count, 10 + Ord(E));
    end;
  Check(Count = 22, 192);
  Count := 0;
  for var E in [eB..eC] do
    begin
      Check(TI(E) = TypeInfo(TEnum), 193);
      Inc(Count, 10 + Ord(E));
    end;
  Check(Count = 23, 194);
  S := [eA, eC];
  Count := 0;
  for var E in S do
    begin
      Check(TI(E) = TypeInfo(TEnum), 67);
      Inc(Count, Ord(E));
    end;
  Check(Count = 2, 68);
  Count := 0;
  for var E in TEnum do
    Inc(Count);
  Check(Count = 3, 69);
  { a 64-bit loop counter needs a 64-bit target, as for any for loop }
{$ifdef cpu64}
  for var I: Int64 := 1 to 1 do
    Check(TI(I) = TypeInfo(Int64), 70);
{$endif cpu64}
  for var I := 3 downto 1 do
    Count := I;
  Check(Count = 1, 71);
  { the characters of an explicitly typecast string constant }
  Count := 0;
  for var W in WideString('ab') do
    begin
      Check(TI(W) = TypeInfo(WideChar), 72);
      Inc(Count);
    end;
  Check(Count = 2, 73);
end;

{ in a generic, "for var" and "var x :=" over a value of the type parameter take their type
  when the generic is specialized }
procedure ForInGeneric<T>(const aC: T; aExpected: Integer; aElement: PTypeInfo);
var
  N: Integer;
begin
  N := 0;
  for var X in aC do
    begin
      Check(TI(X) = aElement, 142);
      Inc(N);
    end;
  var Y := aC;
  for var I := Low(Y) to High(Y) do
    Inc(N, 10);
  Check(N = aExpected, 141);
end;

procedure Shadowing;
begin
  Global := 1;
  begin
    var Global := 'local';
    Check(Global = 'local', 81);
  end;
  Check(Global = 1, 82);
end;

function OwnName: Integer;
begin
  var OwnName := 2;
  Result := OwnName * 10;
end;

procedure Siblings;
begin
  begin
    var X := 1;
    Check(X = 1, 91);
  end;
  begin
    var X := 'one';
    Check(X = 'one', 92);
  end;
end;

procedure Statements;
label
  L;
var
  N: Integer;
begin
  N := 0;
L:
  var X := N + 1;
  N := X;
  if N < 3 then
    goto L;
  Check(N = 3, 101);
  case N of
    3: var Y := 1;
  else
    Check(False, 105);
  end;
  case N of
    0: var Y2 := 1;
  else
    var Z := 2;
    Check(Z = 2, 102);
  end;
  try
    Abort;
  except
    on E: EAbort do
      begin
        var M := E.Message;
        Check(M <> '', 103);
      end;
  end;
  with TObject.Create do
    begin
      var CN := ClassName;
      Check(CN = 'TObject', 104);
      Free;
    end;
  while N > 100 do
    var W := N - 1;
  repeat
    var R := 1;
    N := R;
  until N = 1;
end;

type
  TBox<T> = record
    V: T;
  end;
  TObj = class
    F: Integer;
    procedure M;
  end;

procedure TObj.M;
begin
  F := 7;
end;

var
  Calls: Integer;

procedure Q;
begin
  Inc(Calls);
end;

procedure QC; cdecl;
begin
  Inc(Calls, 10);
end;

procedure QS; stdcall;
begin
  Inc(Calls, 100);
end;

function G(A: Integer): Integer;
begin
  Result := A + 1;
end;

{ anonymous types in an inline declaration and a typed for var, read as a var section reads
  them: procedure types with their calling convention, pointer types, a specialization }
procedure TypeForms;
var
  N: Integer;
begin
  Calls := 0;
  var P: procedure := Q;
  P();
  var F: function(A: Integer): Integer := G;
  Check(F(4) = 5, 130);
  var PC: procedure cdecl := QC;
  PC();
  var PS: procedure stdcall;
  PS := QS;
  PS();
  Check(Calls = 111, 131);
  var O := TObj.Create;
  var M: procedure of object := O.M;
  M();
  Check(O.F = 7, 132);
  O.Free;
  var R: reference to procedure := Q;
  R();
  Check(Calls = 112, 133);
  N := 3;
  var PN: ^Integer := @N;
  PN^ := 4;
  Check(N = 4, 134);
  const CP: ^Integer = nil;
  Check(CP = nil, 135);
  var A: array of TProcedure := [Q, Q];
  for var E: procedure in A do
    E();
  Check(Calls = 114, 136);
  var B: array of TBox<Integer>;
  SetLength(B, 2);
  B[1].V := 5;
  N := 0;
  for var X: TBox<Integer> in B do
    N := N + X.V;
  Check(N = 5, 137);
  var PA: array of PInteger := [@N];
  for var Y: ^Integer in PA do
    Check(Y^ = 5, 138);
end;

{ an integer constant that carries a type of at least 4 bytes keeps it -- one typecast
  explicitly, the Low of such a type, a constant declared from one; one of a smaller type
  and a folded expression are typed by their value; a literal bound of a for loop takes
  the other bound's type, a typed one does not (as in Delphi) }
procedure TypedConstants;
var
  LBig: TBig;
  N: Integer;
begin
  var A := Cardinal(5);
  Check(TI(A) = TypeInfo(Cardinal), 150);
  var B := Integer(5);
  Check(TI(B) = TypeInfo(Longint), 151);
  var C := TMyInt(5);
  Check(TI(C) = TypeInfo(TMyInt), 152);
  var D := TBig(5);
  Check(TI(D) = TypeInfo(TBig), 153);
  var E := TMyWord(5);
  Check(TI(E) = TypeInfo(Longint), 154);
  var F := Low(Cardinal);
  Check(TI(F) = TypeInfo(Cardinal), 155);
  var G := CCard;
  Check(TI(G) = TypeInfo(Cardinal), 156);
  var H := Cardinal(5) + 1;
  Check((TI(H) = TypeInfo(Longint)) and (H = 6), 157);
  var I := CMyInt;
  Check(TI(I) = TypeInfo(TMyInt), 158);
  var J := TMyInt(Byte(5));
  Check(TI(J) = TypeInfo(TMyInt), 159);
  N := 0;
  for var K := GC to 5 do
    begin
      Check(TI(K) = TypeInfo(Cardinal), 160);
      Inc(N);
    end;
  Check(Cardinal(N) = 6 - GC, 161);
  for var K := Cardinal(0) to 1 do
    Check(TI(K) = TypeInfo(Cardinal), 162);
  for var K := 0 to Cardinal(1) do
    Check(TI(K) = TypeInfo(Cardinal), 163);
  for var K := TMyInt(0) to 1 do
    Check(TI(K) = TypeInfo(Longint), 164);
  N := 0;
  for var K := 0 to GC - 1 do
    begin
      Check(TI(K) = TypeInfo(Cardinal), 165);
      Inc(N);
    end;
  Check(Cardinal(N) = GC, 166);
  { a subrange inside 0..High(Integer) is no Cardinal }
  LBig := 5;
  var L := LBig + 1;
  Check((TI(L) = TypeInfo(Longint)) and (L = 6), 167);
  for var K := LBig to 6 do
    Check(TI(K) = TypeInfo(Longint), 168);
  { a character above #255 needs a WideChar, also where the mode's Char is an AnsiChar }
  var W := #$263A;
  Check((TI(W) = TypeInfo(WideChar)) and (Ord(W) = $263A), 169);
end;

type
  TFoo<T> = class
    V: T;
    constructor Create; overload;
    constructor Create(const aValue: T); overload;
  end;

constructor TFoo<T>.Create;
begin
  V := Default(T);
end;

constructor TFoo<T>.Create(const aValue: T);
begin
  V := aValue;
end;

function MakeFoo<T>(const aValue: T): T;
begin
  var O := TFoo<T>.Create(aValue);
  Check(TI(O) = TypeInfo(TFoo<T>), 174);
  Result := O.V;
  O.Free;
end;

{ a constructor call of a specialized class infers the specialization }
procedure GenericClasses;
begin
  var O := TFoo<Integer>.Create;
  Check(TI(O) = TypeInfo(TFoo<Integer>), 170);
  Check((O.ClassType = TFoo<Integer>) and (O.V = 0), 171);
  O.V := 3;
  Check(O.V = 3, 172);
  O.Free;
  var S := TFoo<string>.Create('ab');
  Check((TI(S) = TypeInfo(TFoo<string>)) and (S.V = 'ab'), 173);
  S.Free;
  Check(MakeFoo<Integer>(4) = 4, 175);
end;

type
  TBase = class
    constructor Create; virtual;
    class function Id: Integer; virtual;
  end;
  TDerived = class(TBase)
    N: Integer;
    constructor Create; override;
    class function Id: Integer; override;
  end;
  TDerivedFoo = class(TFoo<Integer>)
  end;

constructor TBase.Create;
begin
end;

class function TBase.Id: Integer;
begin
  Result := 1;
end;

constructor TDerived.Create;
begin
  N := 6;
end;

class function TDerived.Id: Integer;
begin
  Result := 2;
end;

function IsClassRefOf(aInfo: PTypeInfo; aClass: TClass): Boolean;
begin
  Result := (aInfo^.Kind = tkClassRef) and (GetTypeData(aInfo)^.InstanceType = aClass.ClassInfo);
end;

{ a class type as the initial value infers "class of" that class, which also takes a
  descendant and calls its virtual class methods and constructors }
procedure ClassReferences;
begin
  var K := TObject;
  Check(IsClassRefOf(TI(K), TObject), 180);
  K := TBase;
  Check(K = TBase, 181);
  var C := TBase;
  Check(IsClassRefOf(TI(C), TBase), 182);
  Check((C = TBase) and (C.Id = 1), 183);
  C := TDerived;
  Check((C = TDerived) and (C.Id = 2), 184);
  var O := C.Create;
  Check(TI(O) = TypeInfo(TBase), 185);
  Check((O is TDerived) and (TDerived(O).N = 6), 186);
  O.Free;
  var F := TFoo<Integer>;
  Check(IsClassRefOf(TI(F), TFoo<Integer>), 187);
  Check(F = TFoo<Integer>, 188);
  F := TDerivedFoo;
  var G := F.Create(8);
  Check(TI(G) = TypeInfo(TFoo<Integer>), 189);
  Check((G is TDerivedFoo) and (G.V = 8), 190);
  G.Free;
end;

begin
  Constants;
  TypedConstants;
  Expressions;
  Arrays;
  AnonymousFunction;
  ForVar;
  ForInGeneric<string>('abc', 33, TypeInfo(Char));
  var IA: TIntArr := [5, 6];
  ForInGeneric<TIntArr>(IA, 22, TypeInfo(Integer));
  TypeForms;
  GenericClasses;
  ClassReferences;
  var MP: ^Integer := @Global;
  MP^ := 9;
  Check(Global = 9, 139);
  Shadowing;
  Check(OwnName = 20, 111);
  Siblings;
  Statements;
  { the main block's inline variables are static: sibling blocks may reuse a name }
  begin
    var S := 1;
    Check(S = 1, 121);
  end;
  begin
    var S := 'two';
    Check(S = 'two', 122);
  end;
  Writeln('ok');
end.
