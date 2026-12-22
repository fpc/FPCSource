{ %FAIL }
{ %EXPECTMSGS=4001 }
{ an anonymous function that uses an inline variable of the main program is no plain procedural
  value, as one that uses a routine's variable is none }
program tinlvarf8;

{$mode delphi}
{$modeswitch inlinevars}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences}

begin
  var N := 1;
  var P: procedure;
  P := procedure
    begin
      Inc(N);
    end;
  P();
end.