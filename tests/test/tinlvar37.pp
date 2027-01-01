{ a real value gives an inline variable the type Extended in Delphi modes, whatever type it has; only a
  value of a type parameter keeps its type }
program tinlvar37;

{$mode delphiunicode}

type
  TGen<T> = class
    class function Size(V: T): Integer; static;
  end;

class function TGen<T>.Size(V: T): Integer;
begin
  var x := V;
  Result := SizeOf(x);
end;

procedure Test;
begin
  var f1 := 2.7;
  if SizeOf(f1) <> SizeOf(Extended) then
    Halt(1);
  var f2 := Single(2.7);
  if SizeOf(f2) <> SizeOf(Extended) then
    Halt(2);
  var f3 := Double(2.7);
  if SizeOf(f3) <> SizeOf(Extended) then
    Halt(3);
  var f4 := -Single(2.7);
  if SizeOf(f4) <> SizeOf(Extended) then
    Halt(4);
  var s: Single := 2.7;
  var f5 := s;
  if SizeOf(f5) <> SizeOf(Extended) then
    Halt(5);
  var f6 := Single(s);
  if SizeOf(f6) <> SizeOf(Extended) then
    Halt(6);
  var f7 := Currency(2);
  if (SizeOf(f7) <> SizeOf(Currency)) or (f7 <> 2) then
    Halt(7);
  var a: array[0..1] of Single;
  a[0] := 1.5;
  a[1] := 1.5;
  for var f8 in a do
    if (SizeOf(f8) <> SizeOf(Extended)) or (f8 <> 1.5) then
      Halt(8);
  if TGen<Single>.Size(s) <> SizeOf(Single) then
    Halt(9);
end;

begin
  Test;
  Writeln('ok');
end.
