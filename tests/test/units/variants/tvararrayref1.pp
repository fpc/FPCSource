{ %skiptarget=qnx,wdosx,palmos,macosclassic,embedded,zxspectrum,msxdos,amstradcpc,ps1 }
{ VarArrayRef: the result refers to the array of the argument, also if the
  argument is a reference itself. VarArrayRef, VarAsError and VarArrayGet free the
  value that the variable for the result has had }

{$ifdef fpc}{$mode delphi}{$endif}
{$apptype console}

uses
{$ifdef fpc}
{$ifdef unix}
  cwstring,
{$endif unix}
  SysUtils, Variants;
{$else}
  System.SysUtils, System.Variants;
{$endif}

var
  Failed: Boolean;

procedure Check(OK: Boolean; const What: string);
begin
  if not OK then
    begin
      Writeln('wrong: ', What);
      Failed := True;
    end;
end;

procedure TestReferences;
var
  V, R, R2: Variant;
begin
  V := VarArrayCreate([0, 2], varInteger);
  V[0] := 10;
  V[1] := 11;
  V[2] := 12;

  R := VarArrayRef(V);
  Check(TVarData(R).VType = varArray or varByRef or varInteger, 'type');
  Check(TVarData(R).VPointer = @TVarData(V).VArray, 'address');
  if TVarData(R).VPointer <> @TVarData(V).VArray then
    Exit;
  R[1] := 21;
  Check(V[1] = 21, 'write');

  { a reference to a reference }
  R2 := VarArrayRef(R);
  Check(TVarData(R2).VType = varArray or varByRef or varInteger, 'type of the second reference');
  Check(TVarData(R2).VPointer = @TVarData(V).VArray, 'address of the second reference');
  if TVarData(R2).VPointer = @TVarData(V).VArray then
    begin
      R2[2] := 22;
      Check(V[2] = 22, 'write through the second reference');
    end;

  { the same variable for the argument and the result }
  R := VarArrayRef(R);
  Check(TVarData(R).VType = varArray or varByRef or varInteger, 'type of a reference in its own place');
  Check(TVarData(R).VPointer = @TVarData(V).VArray, 'address of a reference in its own place');
end;

procedure TestFree;
var
  S: AnsiString;
  V, R: Variant;
  Raised: Boolean;
begin
  V := VarArrayCreate([0, 1], varInteger);
  SetLength(S, 100);
  FillChar(S[1], 100, 'x');
  R := S;
  Check(StringRefCount(S) = 2, 'string in a variant');
  R := VarArrayRef(V);
  Check(StringRefCount(S) = 1, 'string after a reference');
  R := S;
  R := VarAsError(5);
  Check(StringRefCount(S) = 1, 'string after an error value');
  Check(VarIsError(R) and (TVarData(R).VError = 5), 'error value');
  V[1] := 7;
  R := S;
  R := VarArrayGet(V, [1]);
  Check(StringRefCount(S) = 1, 'string after an element');
  Check(R = 7, 'element');

  { no array }
  Raised := False;
  try
    R := VarArrayRef(5);
  except
    on EVariantInvalidArgError do
      Raised := True;
  end;
  Check(Raised, 'no exception');
end;

begin
  TestReferences;
  TestFree;
  if Failed then
    Halt(1);
  Writeln('ok');
end.
