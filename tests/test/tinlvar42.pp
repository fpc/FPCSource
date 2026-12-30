{ inline variables in mode objfpc: a constructor call of a specialized class infers the
  specialization, a class type infers a class reference }
program tinlvar42;

{$mode objfpc}{$H+}
{$modeswitch inlinevars}

uses
  TypInfo;

type
  generic TFoo<T> = class
    V: T;
    constructor Create; overload;
    constructor Create(const aValue: T); overload;
  end;

constructor TFoo.Create;
begin
  V := Default(T);
end;

constructor TFoo.Create(const aValue: T);
begin
  V := aValue;
end;

procedure Check(aOk: Boolean; aCode: Integer);
begin
  if not aOk then
    begin
      Writeln('check ', aCode, ' failed');
      Halt(aCode);
    end;
end;

generic function MakeFoo<T>(const aValue: T): T;
begin
  var o := specialize TFoo<T>.Create(aValue);
  Check(o.ClassType = specialize TFoo<T>, 1);
  Result := o.V;
  o.Free;
end;

type
  TIntFoo = specialize TFoo<Integer>;
  TStrFoo = specialize TFoo<string>;

procedure Test;
begin
  var o := specialize TFoo<Integer>.Create;
  Check(TypeInfo(o) = TypeInfo(TIntFoo), 2);
  Check(o.ClassType = TIntFoo, 3);
  Check(o.V = 0, 4);
  o.V := 3;
  Check(o.V = 3, 5);
  o.Free;
  var s := specialize TFoo<string>.Create('ab');
  Check(TypeInfo(s) = TypeInfo(TStrFoo), 6);
  Check(s.V = 'ab', 7);
  s.Free;
  Check(specialize MakeFoo<Integer>(4) = 4, 8);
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
  TDerivedFoo = class(specialize TFoo<Integer>)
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
  Check(IsClassRefOf(TypeInfo(K), TObject), 11);
  K := TBase;
  Check(K = TBase, 12);
  var C := TBase;
  Check(IsClassRefOf(TypeInfo(C), TBase), 13);
  Check((C = TBase) and (C.Id = 1), 14);
  C := TDerived;
  Check((C = TDerived) and (C.Id = 2), 15);
  var O := C.Create;
  Check(TypeInfo(O) = TypeInfo(TBase), 16);
  Check((O is TDerived) and (TDerived(O).N = 6), 17);
  O.Free;
  var F := specialize TFoo<Integer>;
  Check(IsClassRefOf(TypeInfo(F), specialize TFoo<Integer>), 18);
  Check(F = specialize TFoo<Integer>, 19);
  F := TDerivedFoo;
  var G := F.Create(8);
  Check(TypeInfo(G) = TypeInfo(TIntFoo), 20);
  Check((G is TDerivedFoo) and (G.V = 8), 21);
  G.Free;
end;

begin
  Test;
  ClassReferences;
  { a static inline variable of the main block }
  var o := specialize TFoo<Integer>.Create(5);
  Check(TypeInfo(o) = TypeInfo(TIntFoo), 9);
  Check(o.V = 5, 10);
  o.Free;
  Writeln('ok');
end.
