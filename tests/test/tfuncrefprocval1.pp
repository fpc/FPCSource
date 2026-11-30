{ a procedure variable's value converted to a function reference where the
  value is not a variable of the procedure type: a typecast, a field, an
  element, a function's result (the compiler used to stop with an internal
  error); the reference keeps the value it was given }
program tfuncrefprocval1;

{$mode delphi}
{$modeswitch functionreferences}

type
  TPlain = procedure;
  TEvt = procedure of object;
  TRef = reference to procedure;

  TRec = record
    P: TPlain;
  end;

  TObj = class
    P: TPlain;
    E: TEvt;
    procedure M;
  end;

var
  gHit: LongInt;
  gRec: TRec;
  gObj, gOther: TObj;
  gProcs: array[0..1] of TPlain;
  gPtrs: array[0..1] of Pointer;

procedure One;
begin
  Inc(gHit);
end;

procedure Ten;
begin
  Inc(gHit, 10);
end;

procedure TObj.M;
begin
  { counts only when called for gObj }
  if Self = gObj then
    Inc(gHit)
  else
    Inc(gHit, 10);
end;

function GetOne: TPlain;
begin
  Result := One;
end;

procedure Check(const aRef: TRef; aCode: LongInt);
begin
  gHit := 0;
  aRef();
  if gHit <> 1 then
    begin
      writeln('failed: row ', aCode, ' got ', gHit);
      halt(aCode);
    end;
end;

procedure InRoutine;
var
  lRef: TRef;
begin
  gRec.P := One;
  lRef := gRec.P;
  gRec.P := Ten;
  Check(lRef, 8);
end;

procedure InGeneric<T>(aCode: LongInt);
var
  lRef: TRef;
begin
  gProcs[1] := One;
  lRef := gProcs[1];
  gProcs[1] := Ten;
  Check(lRef, aCode);
end;

var
  lCode: Pointer;
  lRef: TRef;
begin
  gObj := TObj.Create;
  gOther := TObj.Create;

  lCode := @One;
  lRef := TPlain(lCode);
  lCode := @Ten;
  Check(lRef, 1);

  gPtrs[0] := @One;
  lRef := TPlain(gPtrs[0]);
  gPtrs[0] := @Ten;
  Check(lRef, 2);

  gRec.P := One;
  lRef := gRec.P;
  gRec.P := Ten;
  Check(lRef, 3);

  gObj.P := One;
  lRef := gObj.P;
  gObj.P := Ten;
  Check(lRef, 4);

  gProcs[0] := One;
  lRef := gProcs[0];
  gProcs[0] := Ten;
  Check(lRef, 5);

  lRef := GetOne();
  Check(lRef, 6);

  { a method pointer field: the reference keeps the method and its object }
  gObj.E := gObj.M;
  lRef := gObj.E;
  gObj.E := gOther.M;
  Check(lRef, 7);

  InRoutine;
  InGeneric<LongInt>(9);
  InGeneric<Byte>(10);

  gOther.Free;
  gObj.Free;
  writeln('ok');
end.
