{ a static array of a record with management operators and no fields, passed
  by value to an open array parameter (where the caller copies by-value
  parameters passed by reference, the copy through an array of bytes of the
  value's size, here none, was refused): the callee sees the elements in
  storage of its own and finalizes them there, and the argument is evaluated
  once }
program tzerosizeopenarr1;

{$mode delphi}
{$modeswitch advancedrecords}

type
  TZero = record
    class operator Initialize(var aDest: TZero);
    class operator Finalize(var aDest: TZero);
    class operator AddRef(var aDest: TZero);
    class operator Copy(constref aSrc: TZero; var aDst: TZero);
  end;
  TZeroArr = array[0..2] of TZero;

var
  gArr: TZeroArr;
  gOne: array[0..0] of TZero;
  gFin, gAddRef, gCalls: LongInt;
  gFinAddr, gCalleeAddr, gCalleeAddr2: Pointer;
  gFinElsewhere: Boolean;

class operator TZero.Initialize(var aDest: TZero);
begin
end;

class operator TZero.Finalize(var aDest: TZero);
begin
  if gFin = 0 then
    gFinAddr := @aDest
  else if @aDest <> gFinAddr then
    gFinElsewhere := true;
  Inc(gFin);
end;

class operator TZero.AddRef(var aDest: TZero);
begin
  Inc(gAddRef);
end;

class operator TZero.Copy(constref aSrc: TZero; var aDst: TZero);
begin
end;

function Count(a: array of TZero): LongInt;
begin
  gCalleeAddr := @a[0];
  Result := High(a) + 1;
end;

function CountStd(a: array of TZero): LongInt; stdcall;
begin
  gCalleeAddr := @a[0];
  Result := High(a) + 1;
end;

function CountTwo(a, b: array of TZero): LongInt;
begin
  gCalleeAddr := @a[0];
  gCalleeAddr2 := @b[0];
  Result := (High(a) + 1) * 10 + High(b) + 1;
end;

function Forward(a: array of TZero): LongInt;
begin
  Result := Count(a);
end;

function GetArr: TZeroArr;
begin
  Inc(gCalls);
end;

function GetArrInline: TZeroArr; inline;
begin
  Inc(gCalls);
end;

procedure Check(aGot, aWant, aCode: LongInt);
begin
  if aGot <> aWant then
    begin
      writeln('failed: row ', aCode, ' got ', aGot, ', expected ', aWant);
      halt(aCode);
    end;
end;

procedure Reset;
begin
  gFin := 0;
  gAddRef := 0;
  gCalls := 0;
  gFinAddr := nil;
  gFinElsewhere := false;
end;

{ each element of the callee's copy gets one AddRef and one Finalize }
procedure CheckOps(aFin, aAddRef, aCode: LongInt);
begin
  Check(gFin, aFin, aCode);
  Check(gAddRef, aAddRef, aCode + 1);
end;

begin
  Reset;
  Check(Count(gArr), 3, 1);
  { the callee finalizes its parameter, in the storage it was given, not in
    the caller's }
  Check(gFin, 3, 2);
  if (gCalleeAddr = @gArr[0]) or (gFinAddr <> gCalleeAddr) or gFinElsewhere then
    halt(3);
  Check(gAddRef, 3, 15);
  Reset;
  Check(CountStd(gArr), 3, 4);
  if (gCalleeAddr = @gArr[0]) or (gFinAddr <> gCalleeAddr) or gFinElsewhere then
    halt(5);
  CheckOps(3, 3, 16);
  Reset;
  Check(Count(gOne), 1, 6);
  CheckOps(1, 1, 18);
  Reset;
  Check(Forward(gArr), 3, 7);
  CheckOps(6, 6, 20);
  Reset;
  Check(Count(GetArr), 3, 8);
  Check(gCalls, 1, 9);
  CheckOps(3, 3, 22);
  { two arguments of different lengths in one call: each is given storage
    other than its caller's (two zero-size copies may share one address) }
  Reset;
  Check(CountTwo(gArr, gOne), 31, 10);
  if (gCalleeAddr = @gArr[0]) or (gCalleeAddr2 = @gOne[0]) then
    halt(11);
  CheckOps(4, 4, 24);
  Reset;
  Check(Count(Default(TZeroArr)), 3, 12);
  CheckOps(3, 3, 26);
  Reset;
  Check(Count(GetArrInline), 3, 13);
  Check(gCalls, 1, 14);
  CheckOps(3, 3, 28);
  writeln('ok');
end.
