{ %fail }
{ %expectmsgs=3382 }

{ a type name gives an inline variable no type to infer }
program tinlvarf10;

{$mode delphi}
{$modeswitch inlinevars}

begin
  var t := longint;
end.
