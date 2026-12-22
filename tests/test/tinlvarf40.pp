{ %fail }
{ %expectmsgs=4001 }

{ an array constructor of anonymous functions infers function references of the first one's
  signature: an element of another signature is incompatible with it }
program tinlvarf40;

{$mode delphi}
{$modeswitch inlinevars}

begin
  var A := [procedure begin end, procedure(N: Integer) begin end];
end.
