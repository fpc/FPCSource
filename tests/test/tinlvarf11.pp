{ %fail }
{ %expectmsgs=3382 }

{ a procedure call gives an inline variable no type to infer }
program tinlvarf11;

{$mode delphi}
{$modeswitch inlinevars}

procedure p;
begin
end;


begin
  var x := p;
end.
