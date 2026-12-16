{ tfuncrefprocval1 in objfpc mode: a procedure variable's value that is not a
  variable of the procedure type (a record field, the result of a call through
  a typecast) converted to a function reference }
program tfuncrefprocval2;

{$mode objfpc}
{$modeswitch functionreferences}

type
  TPlain = procedure;
  TFnPlain = function: TPlain;
  TRef = reference to procedure;

  TRec = record
    P: TPlain;
  end;

var
  gHit: LongInt;
  gRec: TRec;

procedure One;
begin
  Inc(gHit);
end;

procedure Ten;
begin
  Inc(gHit, 10);
end;

function GetOne: TPlain;
begin
  Result := @One;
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

var
  lCode: Pointer;
  lRef: TRef;
begin
  gRec.P := @One;
  lRef := gRec.P;
  gRec.P := @Ten;
  Check(lRef, 1);

  lCode := @GetOne;
  lRef := TFnPlain(lCode)();
  Check(lRef, 2);

  writeln('ok');
end.
