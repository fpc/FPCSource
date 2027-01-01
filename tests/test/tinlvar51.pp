{ the name of an inline variable without a type is not in scope inside its own initial
  value: there it is the global variable of the same name }
program tinlvar51;

{$mode objfpc}
{$modeswitch inlinevars}

var
  SomeVar: LongInt = 5;

procedure Test;
begin
  var SomeVar := SomeVar + 1;
  if SomeVar <> 6 then
    Halt(1);
  SomeVar := 10;
end;

begin
  Test;
  { the inline variable is a variable of its own }
  if SomeVar <> 5 then
    Halt(2);
end.
