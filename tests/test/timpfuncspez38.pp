{ In the Delphi modes a non-generic overload is taken before a generic one whose
  type argument would be inferred, when every argument is of its parameter's type
  or close to it; otherwise the generic one is taken as before. }
program timpfuncspez38;

{$mode delphi}
{$modeswitch implicitfunctionspecialization}

type
  TBase = class end;
  TMid = class(TBase) end;
  TLeaf = class(TMid) end;
  TBaseClass = class of TBase;
  TLeafClass = class of TLeaf;

  IThing = interface
    ['{4E5B0E0A-7C0D-4B55-9E0B-0F2C0C2A6D01}']
  end;
  IThing2 = interface(IThing)
    ['{4E5B0E0A-7C0D-4B55-9E0B-0F2C0C2A6D02}']
  end;
  TThing = class(TInterfacedObject, IThing, IThing2) end;

  TConv = record
    V: LongInt;
    class operator Implicit(aValue: LongInt): TConv;
  end;

  TColor = (cRed, cGreen);
  TColors = set of TColor;
  TIntArr = array of LongInt;
  TStatArr = array[0..2] of LongInt;
  TProcType = procedure(aValue: LongInt);

  TH = class
    class function A(aValue: TBase): string; overload;
    class function A<T>(const aValue: T): string; overload;
    class function B(aValue: Int64): string; overload;
    class function B<T>(const aValue: T): string; overload;
    class function C(aValue: Double): string; overload;
    class function C<T>(const aValue: T): string; overload;
    class function F(const aValue: IThing): string; overload;
    class function F<T>(const aValue: T): string; overload;
    class function G(aValue: Pointer): string; overload;
    class function G<T>(const aValue: T): string; overload;
    class function H(const aValue: TConv): string; overload;
    class function H<T>(const aValue: T): string; overload;
    class function I(const aValue: array of LongInt): string; overload;
    class function I<T>(const aValue: T): string; overload;
    class function J(aValue: TBaseClass): string; overload;
    class function J<T>(const aValue: T): string; overload;
    class function K(aValue: TBase; aMore: LongInt = 0): string; overload;
    class function K<T>(const aValue: T): string; overload;
    class function L(aFirst: TBase; aSecond: Int64): string; overload;
    class function L<T>(const aFirst: T; aSecond: LongInt): string; overload;
    class function M(aValue: TBase): string; overload;
    class function M<T>(aValue: T): string; overload;
    class function N(aValue: TBase): string; overload;
    class function N<T: class>(const aValue: T): string; overload;
    class function O(var aValue: Int64): string; overload;
    class function O<T>(var aValue: T): string; overload;
    class function P(aValue: LongInt): string; overload;
    class function P<T>(const aValue: T): string; overload;
    class function Q(aValue: TObject): string; overload;
    class function Q(aValue: TBase): string; overload;
    class function Q<T>(const aValue: T): string; overload;
    class function R(aValue: Byte): string; overload;
    class function R<T>(const aValue: T): string; overload;
    class function S(aValue: Boolean): string; overload;
    class function S<T>(const aValue: T): string; overload;
    class function U(aValue: TColors): string; overload;
    class function U<T>(const aValue: T): string; overload;
    class function V(const aValue: TIntArr): string; overload;
    class function V<T>(const aValue: T): string; overload;
    class function W(aFirst: TBase; aSecond: TBase): string; overload;
    class function W<T>(const aFirst: T; aSecond: TBase): string; overload;
  end;

class operator TConv.Implicit(aValue: LongInt): TConv;
begin
  Result.V := aValue;
end;

class function TH.A(aValue: TBase): string; begin Result := 'plain'; end;
class function TH.A<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.B(aValue: Int64): string; begin Result := 'plain'; end;
class function TH.B<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.C(aValue: Double): string; begin Result := 'plain'; end;
class function TH.C<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.F(const aValue: IThing): string; begin Result := 'plain'; end;
class function TH.F<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.G(aValue: Pointer): string; begin Result := 'plain'; end;
class function TH.G<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.H(const aValue: TConv): string; begin Result := 'plain'; end;
class function TH.H<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.I(const aValue: array of LongInt): string; begin Result := 'plain'; end;
class function TH.I<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.J(aValue: TBaseClass): string; begin Result := 'plain'; end;
class function TH.J<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.K(aValue: TBase; aMore: LongInt): string; begin Result := 'plain'; end;
class function TH.K<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.L(aFirst: TBase; aSecond: Int64): string; begin Result := 'plain'; end;
class function TH.L<T>(const aFirst: T; aSecond: LongInt): string; begin Result := 'generic'; end;
class function TH.M(aValue: TBase): string; begin Result := 'plain'; end;
class function TH.M<T>(aValue: T): string; begin Result := 'generic'; end;
class function TH.N(aValue: TBase): string; begin Result := 'plain'; end;
class function TH.N<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.O(var aValue: Int64): string; begin Result := 'plain'; end;
class function TH.O<T>(var aValue: T): string; begin Result := 'generic'; end;
class function TH.P(aValue: LongInt): string; begin Result := 'plain'; end;
class function TH.P<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.Q(aValue: TObject): string; begin Result := 'plain TObject'; end;
class function TH.Q(aValue: TBase): string; begin Result := 'plain TBase'; end;
class function TH.Q<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.R(aValue: Byte): string; begin Result := 'plain'; end;
class function TH.R<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.S(aValue: Boolean): string; begin Result := 'plain'; end;
class function TH.S<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.U(aValue: TColors): string; begin Result := 'plain'; end;
class function TH.U<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.V(const aValue: TIntArr): string; begin Result := 'plain'; end;
class function TH.V<T>(const aValue: T): string; begin Result := 'generic'; end;
class function TH.W(aFirst: TBase; aSecond: TBase): string; begin Result := 'plain'; end;
class function TH.W<T>(const aFirst: T; aSecond: TBase): string; begin Result := 'generic'; end;

var
  errors: LongInt = 0;

procedure Check(const aRow, aGot, aWant: string);
begin
  if aGot <> aWant then
    begin
      Writeln(aRow, ': got ', aGot, ', expected ', aWant);
      Inc(errors);
    end;
end;

var
  lBase: TBase;
  lMid: TMid;
  lLeaf: TLeaf;
  lObj: TObject;
  lThing: TThing;
  lIntf: IThing;
  lIntf2: IThing2;
  lInt: LongInt;
  lI64: Int64;
  lByte: Byte;
  lWord: Word;
  lSingle: Single;
  lDouble: Double;
  lPtr: Pointer;
  lPInt: PLongInt;
  lConv: TConv;
  lDyn: TIntArr;
  lStat: TStatArr;
  lColors: TColors;
  lBool: Boolean;
  lLBool: LongBool;
  lLeafClass: TLeafClass;
begin
  lBase := TBase.Create;
  lMid := TMid.Create;
  lLeaf := TLeaf.Create;
  lObj := lLeaf;
  lThing := TThing.Create;
  lIntf := lThing;
  lIntf2 := lThing;
  lInt := 1; lI64 := 1; lByte := 1; lWord := 1; lSingle := 1; lDouble := 1;
  lPtr := nil; lPInt := @lInt; lConv.V := 1; lDyn := nil;
  lStat[0] := 0; lColors := [cRed]; lBool := True; lLBool := True; lLeafClass := TLeaf;

  { classes, interfaces and class references }
  Check('the class itself', TH.A(lBase), 'plain');
  Check('a child class', TH.A(lMid), 'plain');
  Check('a grandchild class', TH.A(lLeaf), 'plain');
  Check('nil for a class', TH.A(nil), 'generic');
  Check('an integer for a class', TH.A(lInt), 'generic');
  Check('an ancestor for a class', TH.A(lObj), 'generic');
  Check('by value', TH.M(lLeaf), 'plain');
  Check('a constrained generic', TH.N(lLeaf), 'plain');
  Check('a defaulted further parameter', TH.K(lLeaf), 'plain');
  Check('the nearer of two ancestors', TH.Q(lLeaf), 'plain TBase');
  Check('the only ancestor of two', TH.Q(lThing), 'plain TObject');
  Check('the interface itself', TH.F(lIntf), 'plain');
  Check('a child interface', TH.F(lIntf2), 'plain');
  Check('an instance implementing the interface', TH.F(lThing), 'plain');
  Check('nil for an interface', TH.F(nil), 'generic');
  Check('a class type for a class reference', TH.J(TLeaf), 'plain');
  Check('a child class reference', TH.J(lLeafClass), 'plain');
  Check('two classes, both children', TH.W(lLeaf, lLeaf), 'plain');
  Check('two classes, the second a child', TH.W(lBase, lLeaf), 'plain');

  { pointers }
  Check('an untyped pointer', TH.G(lPtr), 'plain');
  Check('a typed pointer for an untyped one', TH.G(lPInt), 'plain');
  Check('nil for a pointer', TH.G(nil), 'plain');
  Check('an address for a pointer', TH.G(@lInt), 'plain');
  Check('an instance for a pointer', TH.G(lLeaf), 'generic');

  { ordinals }
  Check('Int64 for Int64', TH.B(lI64), 'plain');
  Check('Integer for Int64', TH.B(lInt), 'generic');
  Check('Byte for Int64', TH.B(lByte), 'generic');
  Check('the constant 5 for Int64', TH.B(5), 'generic');
  Check('the constant -1 for Int64', TH.B(-1), 'generic');
  Check('the constant 5000000000 for Int64', TH.B(5000000000), 'plain');
  Check('Integer for Integer', TH.P(lInt), 'plain');
  Check('Byte for Integer', TH.P(lByte), 'generic');
  Check('Word for Integer', TH.P(lWord), 'generic');
  Check('Int64 for Integer', TH.P(lI64), 'generic');
  Check('the constant 5 for Integer', TH.P(5), 'plain');
  Check('the constant -1 for Integer', TH.P(-1), 'plain');
  Check('the constant 70000 for Integer', TH.P(70000), 'plain');
  Check('a constant expression for Integer', TH.P(2 + 3), 'plain');
  Check('a typecast constant for Integer', TH.P(Byte(5)), 'plain');
  Check('the constant 5000000000 for Integer', TH.P(5000000000), 'generic');
  Check('the constant 5 for Byte', TH.R(5), 'plain');
  Check('the constant 300 for Byte', TH.R(300), 'generic');
  Check('Boolean for Boolean', TH.S(lBool), 'plain');
  Check('LongBool for Boolean', TH.S(lLBool), 'plain');
  Check('a comparison for Boolean', TH.S(lInt > 0), 'plain');
  Check('var Int64 for var Int64', TH.O(lI64), 'plain');
  Check('var Integer for var Int64', TH.O(lInt), 'generic');

  { floating point }
  Check('Double for Double', TH.C(lDouble), 'plain');
  Check('Single for Double', TH.C(lSingle), 'generic');
  Check('Integer for Double', TH.C(lInt), 'generic');
  Check('the constant 2 for Double', TH.C(2), 'generic');

  { a conversion by an operator }
  Check('the record itself', TH.H(lConv), 'plain');
  Check('Integer for a record with Implicit', TH.H(lInt), 'generic');

  { arrays and sets }
  Check('a dynamic array for an open array', TH.I(lDyn), 'plain');
  Check('a static array for an open array', TH.I(lStat), 'plain');
  Check('a constructor for an open array', TH.I([1, 2]), 'plain');
  Check('a dynamic array for itself', TH.V(lDyn), 'plain');
  Check('a constructor for a dynamic array', TH.V([1, 2]), 'plain');
  Check('nil for a dynamic array', TH.V(nil), 'generic');
  Check('a set for a set', TH.U(lColors), 'plain');
  Check('a constructor for a set', TH.U([cRed]), 'plain');

  { more than one parameter }
  Check('a child class and Integer for Int64', TH.L(lLeaf, lInt), 'generic');
  Check('the class and Integer for Int64', TH.L(lBase, lInt), 'generic');
  Check('the class and Int64', TH.L(lBase, lI64), 'plain');

  if errors <> 0 then
    Halt(1);
  Writeln('ok');
end.
