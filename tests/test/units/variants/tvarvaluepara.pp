{ A variant passed by value: the routine ends only the value it made for itself,
  and the caller's is intact and ended once, also when the other side is written
  in a language that just copies the 16 or 24 bytes of a variant structure. Such
  a side is played by routines that take the same bytes as a TVarData. }

{$mode objfpc}{$h+}

uses
  Variants;

type
  { counts its values: Copy makes one, Clear ends one }
  TCountType = class(TCustomVariantType)
    procedure Clear(var V: TVarData); override;
    procedure Copy(var Dest: TVarData; const Source: TVarData; const Indirect: Boolean); override;
  end;

  TRecV = record
    v: Variant;
    tag: Int64;
  end;

  TObjV = object
    v: Variant;
  end;

  TObjDerived = object(TObjV)
    tag: Int64;
  end;

  TArrV = array[0..1] of Variant;
  { a pointer cast to it reads the memory the pointer points to }
  TOneV = array[0..0] of Variant;

  TTaker = class
    procedure Take(v: Variant);
  end;

  TTake = procedure(v: Variant);
  TTakeBytes = procedure(v: TVarData);
  TTakeBytesStd = procedure(v: TVarData); stdcall;
  TTakeBytesC = procedure(v: TVarData); cdecl;
  TTakeBytesMethod = procedure(aSelf: TObject; v: TVarData);

var
  CountType: TCountType;
  Live: longint = 0;
  Failed: boolean = false;
  Seen, Seen2: Int64;

procedure TCountType.Clear(var V: TVarData);
begin
  dec(Live);
  V.VType:=varEmpty;
end;

procedure TCountType.Copy(var Dest: TVarData; const Source: TVarData; const Indirect: Boolean);
begin
  inc(Live);
  Dest.VType:=Source.VType;
  Dest.VInt64:=Source.VInt64;
end;

procedure SetCounted(var v: Variant; n: Int64);
begin
  VarClear(v);
  TVarData(v).VType:=CountType.VarType;
  TVarData(v).VInt64:=n;
  inc(Live);
end;

function Make(n: Int64): Variant;
begin
  SetCounted(Result,n);
end;

procedure Take(v: Variant);
begin
  Seen:=TVarData(v).VInt64;
end;

procedure Take2(v1, v2: Variant);
begin
  Seen:=TVarData(v1).VInt64;
  Seen2:=TVarData(v2).VInt64;
end;

procedure TakeOle(v: OleVariant);
begin
  Seen:=TVarData(v).VInt64;
end;

procedure TakeStd(v: Variant); stdcall;
begin
  Seen:=TVarData(v).VInt64;
end;

procedure TakeC(v: Variant); cdecl;
begin
  Seen:=TVarData(v).VInt64;
end;

procedure TTaker.Take(v: Variant);
begin
  Seen:=TVarData(v).VInt64;
end;

procedure TakeRec(r: TRecV);
begin
  Seen:=TVarData(r.v).VInt64;
end;

procedure TakeObj(r: TObjDerived);
begin
  Seen:=TVarData(r.v).VInt64;
end;

procedure TakeArr(a: TArrV);
begin
  Seen:=TVarData(a[1]).VInt64;
end;

procedure Change(v: Variant);
begin
  Seen:=TVarData(v).VInt64;
  SetCounted(v,99);
end;

procedure TakeText(v: Variant);
begin
  if v<>'text' then
    begin
      writeln('a constant: got ',v);
      Failed:=true;
    end;
end;

{ a routine of another language: it may write into its parameter, and ends nothing }
procedure WriteBytes(v: TVarData);
begin
  Seen:=v.VInt64;
  v.VType:=varEmpty;
  v.VInt64:=0;
end;

var
  heldv: PVariant;
  blocks: array[0..7] of pointer;

{ the address of v goes on the stack, so v is evaluated first }
procedure TakeLast(n1, n2, n3, n4, n5, n6, n7, n8: longint; v: Variant);
begin
  Seen:=TVarData(v).VInt64;
end;

{ ends the held value and uses its memory again }
function DropHeldAndGetOne: longint;
var
  i: longint;
begin
  dispose(heldv);
  heldv:=nil;
  for i:=low(blocks) to high(blocks) do
    begin
      getmem(blocks[i],sizeof(Variant));
      fillchar(blocks[i]^,sizeof(Variant),0);
    end;
  Result:=1;
end;

{ the caller keeps the value in a temporary of its own, which ends when this
  routine does }
procedure HeldValue;
begin
  TakeLast(DropHeldAndGetOne,2,3,4,5,6,7,8,TOneV(heldv)[0]);
end;

{ the caller has value n, the routine saw it, and no value was made or ended }
procedure Check(const row: string; const v: TVarData; n: Int64; live0: longint);
begin
  if (v.VType<>CountType.VarType) or (v.VInt64<>n) or (Live<>live0) or (Seen<>n) then
    begin
      writeln(row,': the caller has type ',v.VType,', value ',v.VInt64,
        ' instead of ',n,'; the routine saw ',Seen,'; ',Live-live0,' values more than before');
      Failed:=true;
    end;
  Seen:=-1;
end;

var
  x: Variant;

{ the temporaries of these calls are gone when it returns }
procedure Results;
begin
  Take(Make(21));
  if Seen<>21 then
    begin
      writeln('a function result: the routine saw ',Seen);
      Failed:=true;
    end;
  Take2(Make(22),Make(23));
  if (Seen<>22) or (Seen2<>23) then
    begin
      writeln('two function results: the routine saw ',Seen,' and ',Seen2);
      Failed:=true;
    end;
end;

var
  ole: OleVariant;
  r: TRecV;
  ob: TObjDerived;
  a: TArrV;
  o: TTaker;
  live0, i: longint;
begin
  CountType:=TCountType.Create;
  o:=TTaker.Create;

  SetCounted(x,1);
  live0:=Live;
  Take(x);
  Check('variant',TVarData(x),1,live0);
  TakeStd(x);
  Check('variant, stdcall',TVarData(x),1,live0);
  TakeC(x);
  Check('variant, cdecl',TVarData(x),1,live0);
  o.Take(x);
  Check('variant, method',TVarData(x),1,live0);
  Change(x);
  Check('variant the routine changes',TVarData(x),1,live0);

  TVarData(ole):=TVarData(x);
  inc(Live);
  live0:=Live;
  TakeOle(ole);
  Check('OleVariant',TVarData(ole),1,live0);
  VarClear(ole);

  SetCounted(r.v,2);
  live0:=Live;
  TakeRec(r);
  Check('record',TVarData(r.v),2,live0);

  SetCounted(ob.v,3);
  live0:=Live;
  TakeObj(ob);
  Check('object',TVarData(ob.v),3,live0);

  SetCounted(a[1],4);
  live0:=Live;
  TakeArr(a);
  Check('array',TVarData(a[1]),4,live0);

  TakeText('text');

  live0:=Live;
  Results;
  if Live<>live0 then
    begin
      writeln('function results: ',Live-live0,' values more than before');
      Failed:=true;
    end;

{$if defined(cpuaarch64) and not defined(android) and not defined(embedded)}
  { a variant and a TVarData are passed the same way there }
  SetCounted(x,11);
  live0:=Live;
  TTakeBytes(@Take)(TVarData(x));
  Check('caller passing bytes',TVarData(x),11,live0);
  live0:=Live;
  TTakeBytesStd(@TakeStd)(TVarData(x));
  Check('caller passing bytes, stdcall',TVarData(x),11,live0);
  live0:=Live;
  TTakeBytesC(@TakeC)(TVarData(x));
  Check('caller passing bytes, cdecl',TVarData(x),11,live0);
  live0:=Live;
  TTakeBytesMethod(@TTaker.Take)(o,TVarData(x));
  Check('caller passing bytes, method',TVarData(x),11,live0);
  live0:=Live;
  TTakeBytes(@Change)(TVarData(x));
  Check('caller passing bytes, the routine changes them',TVarData(x),11,live0);

  SetCounted(x,12);
  live0:=Live;
  TTake(@WriteBytes)(x);
  Check('routine taking bytes',TVarData(x),12,live0);

  { another argument ends the value; the routine still sees it }
  new(heldv);
  SetCounted(heldv^,13);
  live0:=Live;
  HeldValue;
  if (Seen<>13) or (Live<>live0-1) then
    begin
      writeln('a value another argument ends: the routine saw ',Seen,'; ',Live-live0,' values more than before');
      Failed:=true;
    end;
  for i:=low(blocks) to high(blocks) do
    freemem(blocks[i]);
{$endif}

  VarClear(x);
  VarClear(r.v);
  VarClear(ob.v);
  VarClear(a[1]);
  o.Free;
  if Live<>0 then
    begin
      writeln('values not ended: ',Live);
      Failed:=true;
    end;
  if Failed then
    halt(1);
  writeln('ok');
end.
