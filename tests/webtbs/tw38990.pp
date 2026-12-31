{ %OPT=-gh }
{ results of functions that return a managed record: every object must be
  freed, and the record must be the only one that holds its object }
program tw38990;

{$mode objfpc}
{$modeswitch advancedrecords}

type
  PObj = ^TObj;
  TObj = record
    Count: LongInt;
  end;

  TRef = record
    Size: Int64;
    P: PObj;
    class operator Initialize(var a: TRef);
    class operator Finalize(var a: TRef);
    class operator AddRef(var a: TRef);
    class operator Copy(constref Src: TRef; var Dst: TRef);
    function Count: LongInt;
  end;

var
  Live: LongInt;

procedure Release(var a: TRef);
begin
  if Assigned(a.P) then
  begin
    Dec(a.P^.Count);
    if a.P^.Count = 0 then
    begin
      Dispose(a.P);
      Dec(Live);
    end;
  end;
  a.P := nil;
end;

class operator TRef.Initialize(var a: TRef);
begin
  a.P := nil;
end;

class operator TRef.Finalize(var a: TRef);
begin
  Release(a);
end;

class operator TRef.AddRef(var a: TRef);
begin
  if Assigned(a.P) then
    Inc(a.P^.Count);
end;

class operator TRef.Copy(constref Src: TRef; var Dst: TRef);
begin
  Release(Dst);
  Dst.P := Src.P;
  if Assigned(Dst.P) then
    Inc(Dst.P^.Count);
end;

function TRef.Count: LongInt;
begin
  if Assigned(P) then
    Result := P^.Count
  else
    Result := 0;
end;

function NewRef: TRef;
var
  r: TRef;
begin
  New(r.P);
  r.P^.Count := 1;
  Inc(Live);
  Result := r;
end;

function NewList(const a: array of TRef): TRef;
begin
  Result := NewRef;
end;

procedure Check(const r: TRef; Expected, Code: LongInt);
begin
  if r.Count <> Expected then
  begin
    WriteLn('count ', r.Count, ', expected ', Expected);
    Halt(Code);
  end;
end;

procedure TestLocal;
var
  r: TRef;
  i: LongInt;
begin
  for i := 0 to 2 do
  begin
    Check(r, Ord(i > 0), 1);
    r := NewList([NewRef]);
    r := NewList([]);
  end;
end;

procedure TestOwnArgument;
var
  r: TRef;
  i: LongInt;
begin
  for i := 0 to 2 do
  begin
    Check(r, Ord(i > 0), 2);
    r := NewList([r]);
  end;
end;

begin
  TestLocal;
  if Live <> 0 then
    Halt(3);
  TestOwnArgument;
  if Live <> 0 then
    Halt(4);
  WriteLn('ok');
end.
