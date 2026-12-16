{ As timpfuncspez38, with more than two candidates, across a class hierarchy, and
  for arguments that are calls or constructors. }
program timpfuncspez40;

{$mode delphi}
{$modeswitch implicitfunctionspecialization}

type
  TBase = class end;
  TLeaf = class(TBase) end;
  TBaseFunc = function: TBase;
  TRec = record V: LongInt; end;
  TIntFunc = function: LongInt;
  TRecFunc = function: TRec;
  TRecRef = reference to function: TRec;

  TH = class
    class function X1(a: TBase; b: Byte): string; overload;
    class function X1(a: TLeaf; b: LongInt): string; overload;
    class function X1<T>(const a: T; b: Byte): string; overload;
    class function X7(a: TBase): string; overload;
    class function X7<T>(const a: T): string; overload;
    class function X8(const a: array of LongInt): string; overload;
    class function X8<T>(const a: T): string; overload;
    class function XA(a: TBase; b: Byte): string; overload;
    class function XA<T>(const a: T; b: LongInt): string; overload;
    class function XC(a: Int64): string; overload;
    class function XC(a: Double): string; overload;
    class function XC<T>(const a: T): string; overload;
    class function XD(a: TBase): string; overload;
    class function XD<T>(const a: T): string; overload;
    class function XD<T>(const a: T; b: LongInt = 0): string; overload;
    class function Y2(a: TBase; const b: array of const): string; overload;
    class function Y2<T>(const a: T; const b: array of const): string; overload;
    class function Y3(a: LongInt): string; overload;
    class function Y3<T>(const a: T): string; overload;
    class function Y4(const a: TRec): string; overload;
    class function Y4<T>(const a: T): string; overload;
    class function Y6(a: TBase; const b: array of const): string; overload;
    class function Y6<T>(const a: T; const b: array of TRec): string; overload;
    class function Y8(a: TBase; const b: array of const): string; overload;
    class function Y8<T>(const a: T; const b: array of TRecFunc): string; overload;
    class function Y9(a: TBase; const b: array of const): string; overload;
    class function Y9<T>(const a: T; const b: array of TRecRef): string; overload;
    class function Y10(a: TBase; const b: array of const): string; overload;
    class function Y10<T>(const a: T; const b: array of QWordBool): string; overload;
  end;

  { the non-generic overload is hidden by one with the same parameters in the descendant }
  TFar5 = class
    class function Y5(a: TBase): string; overload;
    class function Y5<T>(const a: T): string; overload;
  end;
  TNear5 = class(TFar5)
    class function Y5(a: TBase): string; overload;
  end;

  { the non-generic overload in the ancestor, the generic one in the descendant }
  TFar = class
    class function XB(a: TBase): string; overload;
  end;
  TNear = class(TFar)
    class function XB<T>(const a: T): string; overload;
  end;

class function TH.X1(a: TBase; b: Byte): string; begin Result := 'plain TBase,Byte'; end;
class function TH.X1(a: TLeaf; b: LongInt): string; begin Result := 'plain TLeaf,LongInt'; end;
class function TH.X1<T>(const a: T; b: Byte): string; begin Result := 'generic'; end;
class function TH.X7(a: TBase): string; begin Result := 'plain'; end;
class function TH.X7<T>(const a: T): string; begin Result := 'generic'; end;
class function TH.X8(const a: array of LongInt): string; begin Result := 'plain'; end;
class function TH.X8<T>(const a: T): string; begin Result := 'generic'; end;
class function TH.XA(a: TBase; b: Byte): string; begin Result := 'plain'; end;
class function TH.XA<T>(const a: T; b: LongInt): string; begin Result := 'generic'; end;
class function TH.XC(a: Int64): string; begin Result := 'plain Int64'; end;
class function TH.XC(a: Double): string; begin Result := 'plain Double'; end;
class function TH.XC<T>(const a: T): string; begin Result := 'generic'; end;
class function TH.XD(a: TBase): string; begin Result := 'plain'; end;
class function TH.XD<T>(const a: T): string; begin Result := 'generic one'; end;
class function TH.XD<T>(const a: T; b: LongInt): string; begin Result := 'generic two'; end;
class function TH.Y2(a: TBase; const b: array of const): string; begin Result := 'plain'; end;
class function TH.Y2<T>(const a: T; const b: array of const): string; begin Result := 'generic'; end;
class function TH.Y3(a: LongInt): string; begin Result := 'plain'; end;
class function TH.Y3<T>(const a: T): string; begin Result := 'generic'; end;
class function TH.Y4(const a: TRec): string; begin Result := 'plain'; end;
class function TH.Y4<T>(const a: T): string; begin Result := 'generic'; end;
class function TH.Y6(a: TBase; const b: array of const): string; begin Result := 'plain'; end;
class function TH.Y6<T>(const a: T; const b: array of TRec): string; begin Result := 'generic'; end;
class function TH.Y8(a: TBase; const b: array of const): string; begin Result := 'plain'; end;
class function TH.Y8<T>(const a: T; const b: array of TRecFunc): string; begin Result := 'generic'; end;
class function TH.Y9(a: TBase; const b: array of const): string; begin Result := 'plain'; end;
class function TH.Y9<T>(const a: T; const b: array of TRecRef): string; begin Result := 'generic'; end;
class function TH.Y10(a: TBase; const b: array of const): string; begin Result := 'plain'; end;
class function TH.Y10<T>(const a: T; const b: array of QWordBool): string; begin Result := 'generic'; end;
class function TFar5.Y5(a: TBase): string; begin Result := 'plain far'; end;
class function TFar5.Y5<T>(const a: T): string; begin Result := 'generic'; end;
class function TNear5.Y5(a: TBase): string; begin Result := 'plain near'; end;
class function TFar.XB(a: TBase): string; begin Result := 'plain'; end;
class function TNear.XB<T>(const a: T): string; begin Result := 'generic'; end;

function MakeBase: TBase;
begin
  Result := nil;
end;

function MakeInt: LongInt;
begin
  Result := 1;
end;

function MakeRec: TRec;
begin
  Result.V := 1;
end;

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
  lLeaf: TLeaf;
  lBase: TBase;
  lByte: Byte;
  lInt: LongInt;
  lFunc: TBaseFunc;
  lIntFunc: TIntFunc;
  lRecFunc: TRecFunc;
  lRec: TRec;
  lRecRef: TRecRef;
  lQWordBool: QWordBool;
begin
  lIntFunc := MakeInt;
  lRecFunc := MakeRec;
  lLeaf := TLeaf.Create;
  lBase := TBase.Create;
  lByte := 1;
  lInt := 1;
  lFunc := MakeBase;
  lRec.V := 1;
  lRecRef := MakeRec;
  lQWordBool := True;

  { two non-generic overloads and a generic one }
  Check('a child class and LongInt', TH.X1(lLeaf, lInt), 'plain TLeaf,LongInt');
  Check('the class and Byte', TH.X1(lBase, lByte), 'plain TBase,Byte');
  Check('neither non-generic one close, Integer', TH.XC(lInt), 'generic');
  Check('neither non-generic one close, Byte', TH.XC(lByte), 'generic');
  { a non-generic one and two generic ones }
  Check('two generic overloads', TH.XD(lLeaf), 'plain');
  { the generic one would itself need a conversion }
  Check('a child class and Byte, the generic one takes LongInt', TH.XA(lLeaf, lByte), 'plain');
  Check('the class and Byte, the generic one takes LongInt', TH.XA(lBase, lByte), 'plain');
  Check('a child class and LongInt, the generic one takes LongInt', TH.XA(lLeaf, lInt), 'generic');
  { the generic one is declared nearer }
  Check('non-generic in the ancestor, generic in the descendant', TNear.XB(lLeaf), 'generic');
  { arguments that are calls }
  Check('a function variable', TH.X7(lFunc), 'plain');
  Check('a function', TH.X7(MakeBase), 'plain');
  Check('a function call', TH.X7(MakeBase()), 'plain');
  Check('a function variable returning LongInt', TH.Y3(lIntFunc), 'plain');
  Check('a function returning LongInt', TH.Y3(MakeInt), 'plain');
  Check('a function variable returning a record', TH.Y4(lRecFunc), 'plain');
  { the close non-generic overload keeps the generic one out; which non-generic
    overload is then taken is the ordinary ranking's matter, which this test
    leaves alone (Delphi takes (TBase, Byte) here with or without the generic
    overload, FPC (TLeaf, LongInt)) }
  Check('a child class and Byte', Copy(TH.X1(lLeaf, lByte), 1, 5), 'plain');
  { hidden by the descendant's overload }
  Check('a hidden non-generic overload, child class', TNear5.Y5(lLeaf), 'plain near');
  Check('a hidden non-generic overload, the class', TNear5.Y5(lBase), 'plain near');
  { array of const }
  Check('a child class and an array of const', TH.Y2(lLeaf, [1, 'a']), 'plain');
  Check('the class and an array of const', TH.Y2(lBase, [1, 'a']), 'plain');
  { an element an array of const cannot take keeps the non-generic overload from
    being close, so it does not keep the generic one out, and the ordinary ranking
    takes the generic one: a record, and a function variable or a function
    reference, which an array of const calls, returning a record }
  Check('a child class and a constructor of a record', TH.Y6(lLeaf, [lRec]), 'generic');
  Check('a child class and a constructor of a function variable', TH.Y8(lLeaf, [lRecFunc]), 'generic');
  Check('a child class and a constructor of a function reference', TH.Y9(lLeaf, [lRecRef]), 'generic');
  { the same for an element an array of const has no field for }
  Check('a child class and a constructor of a QWordBool', TH.Y10(lLeaf, [lQWordBool]), 'generic');
  { array constructors }
  Check('a constructor of Byte variables', TH.X8([lByte, lByte]), 'plain');
  Check('a constructor of LongInt variables', TH.X8([lInt, lInt]), 'plain');
  Check('an empty constructor', TH.X8([]), 'plain');

  if errors <> 0 then
    Halt(1);
  Writeln('ok');
end.
