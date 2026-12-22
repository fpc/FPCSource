{ %fail }
{ %expectmsgs=5000 }

{ an inline variable declared as the statement of an "on .. do" is not visible after it }
program tinlvarf38;

{$mode delphi}
{$modeswitch inlinevars}

uses
  sysutils;

begin
  try
    abort;
  except
    on e: exception do
      var i := 1;
  end;
  writeln(i);
end.
