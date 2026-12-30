{ a real constant typecast to Single or Double gives an inline variable the type Extended in Delphi modes }
program tinlvar37;

{$mode delphiunicode}
{$modeswitch inlinevars}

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
  { a value that is no constant keeps its type }
  var s: Single := 2.7;
  var f5 := s;
  if SizeOf(f5) <> SizeOf(Single) then
    Halt(5);
  var f6 := Single(s);
  if SizeOf(f6) <> SizeOf(Single) then
    Halt(6);
  var f7 := Currency(2);
  if (SizeOf(f7) <> SizeOf(Currency)) or (f7 <> 2) then
    Halt(7);
end;

begin
  Test;
  Writeln('ok');
end.
