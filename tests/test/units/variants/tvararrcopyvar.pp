{ SafeArrayCopy and VariantCopy copy the elements of an array of variants. }
program tvararrcopyvar;

{$mode objfpc}{$H+}

uses
  VarUtils, Variants;

const
  Count = 3;

var
  Errors: LongInt = 0;

procedure Check(aOk: Boolean; const aName: string);
begin
  if not aOk then
  begin
    writeln('wrong: ', aName);
    Inc(Errors);
  end;
end;

procedure CheckArray(aArray: PVarArray; const aName: string);
var
  i: LongInt;
  v: TVarData;
begin
  for i := 0 to Count - 1 do
  begin
    VariantInit(v);
    Check(SafeArrayGetElement(aArray, @i, @v) = VAR_OK, aName + ', read');
    Check((v.vType = varInteger) and (v.vInteger = 100 + i), aName);
    VariantClear(v);
  end;
end;

var
  Bounds: TVarArrayBoundArray;
  Source, Copy1, Copy2: PVarArray;
  v, w: TVarData;
  i: LongInt;
begin
  Bounds[0].LowBound := 0;
  Bounds[0].ElementCount := Count;
  Source := SafeArrayCreate(varVariant, 1, Bounds);
  Check(Assigned(Source), 'create');
  for i := 0 to Count - 1 do
  begin
    VariantInit(v);
    v.vType := varInteger;
    v.vInteger := 100 + i;
    Check(SafeArrayPutElement(Source, @i, @v) = VAR_OK, 'write');
  end;

  Copy1 := nil;
  Check(SafeArrayCopy(Source, Copy1) = VAR_OK, 'SafeArrayCopy');
  CheckArray(Copy1, 'the element of the copy');
  CheckArray(Source, 'the element of the source');

  VariantInit(v);
  VariantInit(w);
  v.vType := varVariant or varArray;
  v.vArray := Copy1;
  Check(VariantCopy(w, v) = VAR_OK, 'VariantCopy');
  Copy2 := w.vArray;
  Check(Copy2 <> Copy1, 'an array of its own');
  CheckArray(Copy2, 'the element of the copied variant');

  VariantClear(w);
  VariantClear(v);
  SafeArrayDestroy(Source);
  if Errors <> 0 then
    Halt(1);
  writeln('ok');
end.
