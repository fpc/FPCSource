{ %skipcpu=jvm }

{ an open array parameter passed by value: where the caller makes the copy the
  callee works on, the memory of that copy is freed also when the call raises an
  exception }
program topenarrraise1;

{$mode objfpc}{$H+}

type
  TPtrs = array of pointer;
  TStrs = array of string;
  TNothing = record
  end;
  TNothings = array of TNothing;
  TFunc = function(a: array of pointer; aRaise: boolean): longint;
  TRow = procedure;

var
  Ptrs: TPtrs;
  Strs: TStrs;
  Empty: TPtrs;
  Nothings: TNothings;
  Sum: longint;
  Failed: boolean;

procedure RaiseIt;
begin
  raise TObject.Create;
end;

function Take(a: array of pointer; aRaise: boolean): longint;
begin
  { the callee's own copy }
  if high(a)>=0 then
    a[0]:=nil;
  result:=length(a);
  if aRaise then
    RaiseIt;
end;

function TakeStr(a: array of string; aRaise: boolean): string;
begin
  a[0]:='changed';
  result:=a[high(a)]+a[0];
  if aRaise then
    RaiseIt;
end;

function TakeTwo(a: array of pointer; b: array of string; c: longint): longint;
begin
  a[0]:=nil;
  b[0]:='';
  result:=length(a)+length(b)+c;
  RaiseIt;
end;

function TakeConst(a: array of const; aRaise: boolean): longint;
begin
  result:=length(a);
  if aRaise then
    RaiseIt;
end;

function TakeNothings(a: array of TNothing; aRaise: boolean): longint;
begin
  result:=length(a);
  if aRaise then
    RaiseIt;
end;

procedure PassOn(const a: array of pointer);
begin
  Sum:=Sum+Take(a,true);
end;

procedure PassOnConst(const a: array of const);
begin
  Sum:=Sum+TakeConst(a,true);
end;

{ the rows: each makes calls that raise }

procedure DynArray;
begin
  Sum:=Sum+Take(Ptrs,true);
end;

procedure OpenArray;
begin
  PassOn(Ptrs);
end;

procedure SliceOf;
begin
  Sum:=Sum+Take(slice(Ptrs,3),true);
end;

procedure Managed;
begin
  Sum:=Sum+length(TakeStr(Strs,true));
end;

procedure ArrayOfConst;
begin
  PassOnConst([1,'a',pointer(nil)]);
end;

procedure TwoCopies;
begin
  Sum:=Sum+TakeTwo(Ptrs,Strs,1);
end;

procedure NestedCall;
begin
  Sum:=Sum+Take(Ptrs,Take(Ptrs,true)=0);
end;

procedure Indirect;
var
  f: TFunc;
begin
  f:=@Take;
  Sum:=Sum+f(Ptrs,true);
end;

procedure EmptyArray;
begin
  Sum:=Sum+Take(Empty,true);
end;

procedure NoSize;
begin
  Sum:=Sum+TakeNothings(Nothings,true);
end;

procedure InSameRoutine;
var
  i: longint;
begin
  for i:=1 to 3 do
    try
      Sum:=Sum+Take(Ptrs,true);
    except
    end;
  RaiseIt;
end;

procedure Run(Row: TRow);
begin
  try
    Row();
  except
    exit;
  end;
  writeln('no exception');
  halt(1);
end;

procedure Check(const Name: string; Row: TRow);
var
  i: longint;
  before: ptruint;
begin
  { what the first calls allocate for good }
  for i:=1 to 10 do
    Run(Row);
  before:=GetFPCHeapStatus.CurrHeapUsed;
  for i:=1 to 100 do
    Run(Row);
  if GetFPCHeapStatus.CurrHeapUsed<>before then
    begin
      writeln(Name,': ',ptrint(GetFPCHeapStatus.CurrHeapUsed)-ptrint(before),' bytes lost in 100 calls');
      Failed:=true;
    end;
end;

procedure CatchIt;
begin
  try
    Sum:=Sum+Take(Ptrs,true);
  except
  end;
end;

{ the routine that makes the call catches its exception and returns }
procedure CheckCaught;
var
  i: longint;
  before: ptruint;
begin
  before:=0;
  for i:=1 to 110 do
    begin
      CatchIt;
      if i=10 then
        before:=GetFPCHeapStatus.CurrHeapUsed;
    end;
  if GetFPCHeapStatus.CurrHeapUsed<>before then
    begin
      writeln('caught, then returned: ',ptrint(GetFPCHeapStatus.CurrHeapUsed)-ptrint(before),' bytes lost in 100 calls');
      Failed:=true;
    end;
end;

{ the calls are made in one routine, which catches the exception of each }
procedure CheckLoop;
var
  i: longint;
  before: ptruint;
begin
  before:=0;
  for i:=1 to 110 do
    begin
      try
        Sum:=Sum+Take(Ptrs,true);
      except
      end;
      if i=10 then
        before:=GetFPCHeapStatus.CurrHeapUsed;
    end;
  if GetFPCHeapStatus.CurrHeapUsed<>before then
    begin
      writeln('caught in a loop: ',ptrint(GetFPCHeapStatus.CurrHeapUsed)-ptrint(before),' bytes lost in 100 calls');
      Failed:=true;
    end;
end;

procedure CheckValues;
var
  i: longint;
begin
  if (Take(Ptrs,false)<>4) or (Take(Empty,false)<>0) or (Take(slice(Ptrs,3),false)<>3) or
     (TakeStr(Strs,false)<>'s3changed') or (TakeConst([1,2],false)<>2) or (TakeNothings(Nothings,false)<>4) then
    begin
      writeln('wrong result');
      Failed:=true;
    end;
  for i:=0 to high(Ptrs) do
    if (Ptrs[i]<>@Ptrs) or (Strs[i]<>'s'+chr(ord('0')+i)) then
      begin
        writeln('argument ',i,' changed');
        Failed:=true;
      end;
end;

var
  i: longint;
begin
  setlength(Ptrs,4);
  setlength(Strs,4);
  setlength(Nothings,4);
  for i:=0 to high(Ptrs) do
    begin
      Ptrs[i]:=@Ptrs;
      Strs[i]:='s'+chr(ord('0')+i);
    end;
  CheckValues;
  Check('dynamic array',@DynArray);
  Check('open array passed on',@OpenArray);
  Check('slice',@SliceOf);
  Check('array of string',@Managed);
  Check('array of const passed on',@ArrayOfConst);
  Check('two copies',@TwoCopies);
  Check('nested call',@NestedCall);
  Check('indirect call',@Indirect);
  Check('empty array',@EmptyArray);
  Check('elements without a size',@NoSize);
  Check('caught in the same routine',@InSameRoutine);
  CheckCaught;
  CheckLoop;
  CheckValues;
  if Failed then
    halt(2);
  writeln('ok');
end.
