{ %opt=-O3 }

{ a register copy whose upper half is zeroed stops standing for the original
  once an instruction writes a part of it: each element got the index instead of
  the value loaded }

{$mode objfpc}

const
  Count = 40;

type
  TItem = record
    v: smallint;
    n: longint;
  end;

var
  Failed: boolean = false;
  Source: array[0..Count-1] of longint;

procedure Check(const what: string; i, got, expected: longint);
begin
  if got<>expected then
    begin
      writeln(what,' ',i,': ',got,' instead of ',expected);
      Failed:=true;
    end;
end;

{ the loop variable is in memory, as a nested routine uses it }

procedure Bytes;
var
  i: longint;
  words: array[0..Count-1] of word;
  b: array[0..Count-1] of byte;

  procedure Compare;
  var
    k: longint;
  begin
    for k:=0 to i do
      Check('byte',k,b[k],$61+k mod 26);
  end;

begin
  for i:=0 to Count-1 do
    begin
      words[i]:=$61+word(i mod 26);
      b[i]:=byte(words[i]);
    end;
  i:=Count-1;
  Compare;
end;

procedure Words;
var
  i: longint;
  items: array[0..Count-1] of TItem;

  procedure Compare;
  var
    k: longint;
  begin
    for k:=0 to i do
      Check('word',k,items[k].v,1000+k);
  end;

begin
  for i:=0 to Count-1 do
    items[i].v:=Source[i];
  i:=Count-1;
  Compare;
end;

var
  j: longint;
begin
  for j:=0 to Count-1 do
    Source[j]:=1000+j;
  Bytes;
  Words;
  if Failed then
    halt(1);
end.
