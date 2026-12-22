{ %fail }
{ %expectmsgs=5000 }

{ a variable of a repeat body is not visible in its until condition }
program tinlvarf15;

{$mode delphi}
{$modeswitch inlinevars}

begin
  repeat
    var i := 1;
  until i = 1;
end.
