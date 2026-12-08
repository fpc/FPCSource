{ %skipcpu=jvm }
{ procedural types specialized one after the other inside the declaration of
  another generic each keep the calling convention of their own declaration,
  and a procedural type declared after the specialization keeps this
  program's default, which differs from the last inner one }
program tgenspeccall3;

{$mode objfpc}
{$calling cdecl}

uses
  ugenspeccall3;

var
  Sum: LongInt;

procedure AddPlain(a: LongInt);
begin
  Sum:=Sum+a*100;
end;

type
  TIntPair = specialize TPair<LongInt>;
  TPlain = procedure(a: LongInt);

procedure AddFirst(a: LongInt); cdecl;
begin
  Sum:=Sum+a;
end;

procedure AddSecond(a: LongInt); stdcall;
begin
  Sum:=Sum+a*10;
end;

var
  p: TIntPair;
  pl: TPlain;
begin
  Sum:=0;
  p:=TIntPair.Create;
  p.First:=@AddFirst;
  p.Second:=@AddSecond;
  pl:=@AddPlain;
  p.First(1);
  p.Second(2);
  pl(3);
  p.Free;
  if Sum<>321 then
    halt(1);
end.
