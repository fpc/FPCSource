{ %skipcpu=jvm }
{ %opt=-O2 }
{ A finally block that reads or writes parameters passed on the stack: on
  targets that generate exception filters as procedures of their own, the
  filter reaches them through the parent's frame, which it must also have when
  it is called during the unwinding of an exception }
{$mode objfpc}
uses
  SysUtils;

var
  Seen: array[1..7] of ptrint;

procedure Sink(a: pointer; b: ptrint; c: longint; d: pointer; e, f: ptrint; g: longint); noinline;
begin
  Seen[1] := ptrint(a);
  Seen[2] := b;
  Seen[3] := c;
  Seen[4] := ptrint(d);
  Seen[5] := e;
  Seen[6] := f;
  Seen[7] := g;
end;

{ the filter's first instruction after it takes the parent's frame loads a
  parameter passed on the stack }
procedure LoadFirst(a1, a2, a3, a4, a5, a6, a7, a8: ptrint; p9: ptrint; p10: longint; p11: pointer;
  p12, p13: ptrint; p14: longint; doraise: boolean); noinline;
var
  l: pointer;
begin
  l := pointer(a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8);
  try
    if doraise then
      raise Exception.Create('raised');
  finally
    Sink(l, p9, p10, p11, p12, p13, p14);
  end;
end;

{ the filter's first instruction after it takes the parent's frame stores to
  a parameter passed on the stack }
procedure StoreFirst(a1, a2, a3, a4, a5, a6, a7, a8: ptrint; p9: ptrint; p10: longint; p11: pointer;
  p12, p13: ptrint; p14: longint; doraise: boolean); noinline;
var
  l: pointer;
begin
  l := pointer(a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8);
  try
    if doraise then
      raise Exception.Create('raised');
  finally
    begin
      p10 := 0;
      Sink(l, p9, p10, p11, p12, p13, p14);
    end;
  end;
end;

function Matches(p10: longint): boolean;
const
  Want: array[1..7] of ptrint = (36, 9001, 0, 9003, 9004, 9005, 9006);
var
  i: longint;
begin
  Matches := Seen[3] = p10;
  for i := 1 to 7 do
    if (i <> 3) and (Seen[i] <> Want[i]) then
      Matches := false;
end;

var
  Failures: longint;

{ each case records its failures in two bits of its own, so that a wrong
  value in one case does not hide the others; a crash ends them all }
procedure RunCase(Store, DoRaise: boolean; Bit: longint);
var
  raised: boolean;
begin
  FillChar(Seen, SizeOf(Seen), 0);
  raised := false;
  try
    if Store then
      StoreFirst(1, 2, 3, 4, 5, 6, 7, 8, 9001, 9002, pointer(9003), 9004, 9005, 9006, DoRaise)
    else
      LoadFirst(1, 2, 3, 4, 5, 6, 7, 8, 9001, 9002, pointer(9003), 9004, 9005, 9006, DoRaise);
  except
    on E: Exception do
      raised := E.Message = 'raised';
  end;
  if raised <> DoRaise then
    Failures := Failures or Bit;
  if (Store and not Matches(0)) or (not Store and not Matches(9002)) then
    Failures := Failures or (Bit shl 1);
end;

begin
  Failures := 0;
  RunCase(false, false, 1);
  RunCase(false, true, 4);
  RunCase(true, false, 16);
  RunCase(true, true, 64);
  if Failures <> 0 then
    begin
      writeln('failures ', Failures);
      halt(1);
    end;
  writeln('ok');
end.
