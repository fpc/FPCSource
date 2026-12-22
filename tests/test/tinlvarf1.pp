{ %FAIL }
{ %EXPECTMSGS=3382 }
{ an empty set has no element type an inline variable can take }
program tinlvarf1;

{$mode delphi}
{$modeswitch inlinevars}

begin
  var x := [] + [];
end.
