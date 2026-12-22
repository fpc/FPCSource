{ %fail }
{ %expectmsgs=3382 }

{ the type inferred from an anonymous function is a function reference, which needs the
  functionreferences modeswitch as a declared one does }
program tinlvarf39;

{$mode objfpc}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences-}
{$modeswitch inlinevars}

begin
  var p := procedure begin end;
end.
