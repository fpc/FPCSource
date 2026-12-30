{ inline variables, mode delphi: "var x := Default(T)" of a type parameter T gives x the type T,
  also where a constant of that type would give another one. See tinlvar65 for mode objfpc }
program tinlvar66;

{$mode delphi}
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

  TGen<T> = class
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

procedure SetTo<T>(var aVar: T; const aValue: T);
begin
  aVar := aValue;
end;

procedure Test<T>(aCode: Integer; const aValue: T);
begin
  var V := Default(T);
  Check(aCode, 1, TypeInfo(V) = TypeInfo(T));
  Check(aCode, 2, SizeOf(V) = SizeOf(T));
  Check(aCode, 3, V = Default(T));
  { a var parameter needs the very type }
  SetTo<T>(V, aValue);
  Check(aCode, 4, V = aValue);
  var P := (Default(T));
  Check(aCode, 5, TypeInfo(P) = TypeInfo(T));
end;

{ types without "=" }
procedure TestType<T>(aCode: Integer; const aValue: T);
begin
  var V := Default(T);
  Check(aCode, 1, TypeInfo(V) = TypeInfo(T));
  Check(aCode, 2, SizeOf(V) = SizeOf(T));
  V := aValue;
end;

class procedure TGen<T>.Run(aCode: Integer);
begin
  var V := Default(T);
  Check(aCode, 1, TypeInfo(V) = TypeInfo(T));
  Check(aCode, 2, V = Default(T));
end;

{ Default of another type keeps the rules of a constant, whatever T is }
procedure TestOther<T>(aCode: Integer);
begin
  var V := Default(Byte);
  Check(aCode, 1, TypeInfo(V) = TypeInfo(LongInt));
  Check(aCode, 2, V = 0);
end;

{ part of a larger expression }
procedure TestOperation<T>(aCode: Integer; const aValue: T);
begin
  var V := Default(T) + aValue;
  Check(aCode, 1, V = aValue);
end;

{ in mode delphi an inline constant is a read-only variable }
procedure TestConst<T>(aCode: Integer);
begin
  const C = Default(T);
  Check(aCode, 1, TypeInfo(C) = TypeInfo(T));
  Check(aCode, 2, C = Default(T));
end;

var
  P: TPoint3;
begin
  Test<Byte>(10, 200);
  Test<ShortInt>(11, -100);
  Test<Word>(12, 60000);
  Test<Integer>(13, -5);
  Test<Cardinal>(14, 4000000000);
  Test<Int64>(15, -5000000000);
  Test<QWord>(16, 5000000000);
  Test<TSub>(17, 7);
  Test<Boolean>(18, True);
  Test<TEnum>(19, eC);
  Test<AnsiChar>(20, 'a');
  Test<WideChar>(21, 'a');
  Test<Single>(22, 1.5);
  Test<Double>(23, 1.5);
  Test<Extended>(24, 1.5);
  Test<Currency>(25, 1.5);
  Test<ShortString>(26, 'abc');
  Test<TStr10>(27, 'abc');
  Test<AnsiString>(28, 'abc');
  Test<UTF8String>(29, 'abc');
  Test<UnicodeString>(30, 'abc');
  Test<WideString>(31, 'abc');
  Test<Pointer>(32, @P);
  Test<IInterface>(33, nil);
  Test<TObject>(34, nil);

  P.X := 1;
  TestType<TPoint3>(40, P);
  TestType<TIntArray>(41, TIntArray.Create(1, 2));

  TGen<Byte>.Run(50);
  TGen<Single>.Run(51);
  TGen<UnicodeString>.Run(52);

  TestOther<Byte>(60);
  TestOther<string>(61);

  TestOperation<Byte>(70, 200);
  TestOperation<Double>(71, 1.5);
  TestOperation<string>(72, 'abc');

  TestConst<Byte>(80);
  TestConst<Single>(81);
  Writeln('ok');
end.
