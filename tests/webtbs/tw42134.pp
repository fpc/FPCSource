{ %OPT=-O2 }
{ https://gitlab.com/freepascal.org/fpc/source/-/issues/42134 }
{ The temporary of a managed expression in a finally block has to be
  released. On aarch64-win64 the outlined finally routine kept such
  temporaries in its own stack frame, where the finalization of the
  parent did not reach them. }
program tw42134;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

uses
  SysUtils;

type
  TRec = record
    S: AnsiString;
    class operator Initialize(var R: TRec);
    class operator Finalize(var R: TRec);
  end;

var
  Sum: SizeInt;
  Inits, Finis: SizeInt;
  EmptyTouched: Boolean;

class operator TRec.Initialize(var R: TRec);
begin
  Inc(Inits);
end;

class operator TRec.Finalize(var R: TRec);
begin
  Inc(Finis);
end;

function MakeRec(const S: AnsiString): TRec;
begin
  Result.S := S;
end;

procedure UseA(const S: AnsiString);
begin
  Inc(Sum, Length(S));
end;

procedure UseU(const S: UnicodeString);
begin
  Inc(Sum, Length(S));
end;

procedure UseV(S: AnsiString);
begin
  Inc(Sum, Length(S));
end;

procedure OneCall(const Body: AnsiString);
begin
  try
    UseA(Body);
  finally
    UseA(Body + 'one');
  end;
end;

procedure ThreeCalls(const Body: AnsiString);
begin
  try
    UseA(Body);
  finally
    UseA(Body + 'one');
    UseV(Body + 'two');
    UseA(Body + 'three');
  end;
end;

procedure Unicode(const Body: UnicodeString);
begin
  try
    UseU(Body);
  finally
    UseU(Body + 'one');
  end;
end;

procedure WithLocal(const Body: AnsiString);
var
  L: AnsiString;
begin
  L := Body + 'local';
  try
    UseA(L);
  finally
    UseA(L + Body + 'one');
  end;
end;

procedure RaiseInTry(const Body: AnsiString);
begin
  try
    raise Exception.Create('x');
  finally
    UseA(Body + 'one');
  end;
end;

{ an inlined call in the finally part gives the handler its own implicit
  finally }
procedure Inlined(const Body: AnsiString);
begin
  try
    UseA(Body);
  finally
    UseA(Body + IntToStr(Length(Body)));
  end;
end;

{ two handlers in one routine: neither may touch the temps of the other }
procedure Siblings(const Body: AnsiString);
begin
  try
    UseA(Body);
  finally
    UseA(Body + 'first');
  end;
  try
    UseA(Body);
  finally
    Inc(Sum);
  end;
  try
    UseA(Body);
  finally
    UseU(UnicodeString(Body) + 'third');
  end;
end;

{ managed record temporaries: every Initialize needs its Finalize, and a
  handler without temporaries must not touch the record slot of the other
  one (handlers are generated in reverse source order, so the empty one is
  generated after the record slot exists) }
procedure Records(const Body: AnsiString);
var
  I0, F0: SizeInt;
begin
  I0 := Inits;
  F0 := Finis;
  try
    UseA(Body);
  finally
    Inc(Sum);
  end;
  if (Inits <> I0) or (Finis <> F0) then
    EmptyTouched := True;
  try
    UseA(Body);
  finally
    UseA(MakeRec(Body + 'rec').S);
  end;
end;

function GetSS(N: Integer): ShortString;
begin
  Result := 'ss';
  Result[1] := Chr(65 + N);
end;

procedure UseSS(const S: ShortString);
begin
  Inc(Sum, Length(S));
end;

procedure Dirty;
var
  A: array[0..2047] of Byte;
begin
  FillChar(A, SizeOf(A), $F1);
  Inc(Sum, A[5]);
end;

{ the handler generated later must not get a string slot of the handler
  generated before it handed out again through a freed ShortString block }
procedure Reuse(const Body: AnsiString);
begin
  try
    Inc(Sum);
  finally
    UseSS(GetSS(1));
    UseA(Body + 'b');
  end;
  try
    Inc(Sum);
  finally
    UseA(Body + 'a');
    UseSS(GetSS(2));
  end;
end;

procedure Run(const Body: AnsiString);
begin
  OneCall(Body);
  ThreeCalls(Body);
  Unicode(UnicodeString(Body));
  WithLocal(Body);
  Inlined(Body);
  Siblings(Body);
  Records(Body);
  Dirty;
  Reuse(Body);
  try
    RaiseInTry(Body);
  except
    on E: Exception do
      Inc(Sum, Length(E.Message));
  end;
end;

var
  Body: AnsiString;
  Before, After: PtrUInt;
begin
  Body := 'dir' + IntToStr(Length(ParamStr(0)) mod 10) + '\';
  { first run: allocations that stay, e.g. for the exception class }
  Run(Body);
  Before := GetFPCHeapStatus.CurrHeapUsed;
  Run(Body);
  After := GetFPCHeapStatus.CurrHeapUsed;
  if After <> Before then
    begin
      Writeln('leaked ', PtrInt(After - Before), ' bytes');
      Halt(1);
    end;
  if EmptyTouched then
    begin
      Writeln('a handler without temporaries initialised or finalised a TRec');
      Halt(3);
    end;
  if Inits <> Finis then
    begin
      Writeln('TRec: ', Inits, ' Initialize, ', Finis, ' Finalize');
      Halt(2);
    end;
  Writeln('ok');
end.
