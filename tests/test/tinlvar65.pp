{ inline variables, mode objfpc: "var x := Default(T)" of a type parameter T gives x the type T,
  also where a constant of that type would give another one. See tinlvar66 for mode delphi }
program tinlvar65;

{$mode objfpc}{$H+}
{$modeswitch inlinevars}

uses
  TypInfo;

type
  TEnum = (eA, eB, eC);
  TSub = -3..7;
  TStr10 = string[10];
  TIntArray = array of Integer;

  TPoint3 = record
    X, Y, Z: Integer;
  end;

  generic TGen<T> = class
    class procedure Run(aCode: Integer); static;
  end;

procedure Check(aCode, aSub: Integer; aOk: Boolean);
begin
  if not aOk then
    begin
      Writeln('check ', aCode, '.', aSub, ' failed');
      Halt(aCode);
    end;
end;

generic procedure SetTo<T>(var aVar: T; const aValue: T);
begin
  aVar := aValue;
end;

generic procedure Test<T>(aCode: Integer; const aValue: T);
begin
  var V := Default(T);
  Check(aCode, 1, TypeInfo(V) = TypeInfo(T));
  Check(aCode, 2, SizeOf(V) = SizeOf(T));
  Check(aCode, 3, V = Default(T));
  { a var parameter needs the very type }
  specialize SetTo<T>(V, aValue);
  Check(aCode, 4, V = aValue);
  var P := (Default(T));
  Check(aCode, 5, TypeInfo(P) = TypeInfo(T));
end;

{ types without "=" }
generic procedure TestType<T>(aCode: Integer; const aValue: T);
begin
  var V := Default(T);
  Check(aCode, 1, TypeInfo(V) = TypeInfo(T));
  Check(aCode, 2, SizeOf(V) = SizeOf(T));
  V := aValue;
end;

class procedure TGen.Run(aCode: Integer);
begin
  var V := Default(T);
  Check(aCode, 1, TypeInfo(V) = TypeInfo(T));
  Check(aCode, 2, V = Default(T));
end;

{ Default of another type keeps the rules of a constant, whatever T is }
generic procedure TestOther<T>(aCode: Integer);
begin
  var V := Default(Byte);
  Check(aCode, 1, TypeInfo(V) = TypeInfo(LongInt));
  Check(aCode, 2, V = 0);
end;

{ part of a larger expression }
generic procedure TestOperation<T>(aCode: Integer; const aValue: T);
begin
  var V := Default(T) + aValue;
  Check(aCode, 1, V = aValue);
end;

{ in mode objfpc an inline constant with a constant value is a true constant }
generic procedure TestConst<T>(aCode: Integer);
begin
  const C = Default(T);
  var A: array[0..C] of Byte;
  Check(aCode, 1, Length(A) = 1);
  Check(aCode, 2, IsConstValue(C));
end;

var
  P: TPoint3;
begin
  specialize Test<Byte>(10, 200);
  specialize Test<ShortInt>(11, -100);
  specialize Test<Word>(12, 60000);
  specialize Test<Integer>(13, -5);
  specialize Test<Cardinal>(14, 4000000000);
  specialize Test<Int64>(15, -5000000000);
  specialize Test<QWord>(16, 5000000000);
  specialize Test<TSub>(17, 7);
  specialize Test<Boolean>(18, True);
  specialize Test<TEnum>(19, eC);
  specialize Test<AnsiChar>(20, 'a');
  specialize Test<WideChar>(21, 'a');
  specialize Test<Single>(22, 1.5);
  specialize Test<Double>(23, 1.5);
  specialize Test<Extended>(24, 1.5);
  specialize Test<Currency>(25, 1.5);
  specialize Test<ShortString>(26, 'abc');
  specialize Test<TStr10>(27, 'abc');
  specialize Test<AnsiString>(28, 'abc');
  specialize Test<UTF8String>(29, 'abc');
  specialize Test<UnicodeString>(30, 'abc');
  specialize Test<WideString>(31, 'abc');
  specialize Test<Pointer>(32, @P);
  specialize Test<IInterface>(33, nil);
  specialize Test<TObject>(34, nil);

  P.X := 1;
  specialize TestType<TPoint3>(40, P);
  specialize TestType<TIntArray>(41, TIntArray.Create(1, 2));

  specialize TGen<Byte>.Run(50);
  specialize TGen<Single>.Run(51);
  specialize TGen<UnicodeString>.Run(52);

  specialize TestOther<Byte>(60);
  specialize TestOther<string>(61);

  specialize TestOperation<Byte>(70, 200);
  specialize TestOperation<Double>(71, 1.5);
  specialize TestOperation<string>(72, 'abc');

  specialize TestConst<Byte>(80);
  specialize TestConst<Integer>(81);
  Writeln('ok');
end.
