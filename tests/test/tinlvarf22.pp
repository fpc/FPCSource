{ %fail }
{ %expectmsgs=5002 }

{ an inline variable cannot redeclare the variable of an enclosing on clause }
program tinlvarf22;

{$mode delphi}
{$modeswitch inlinevars}

uses
  sysutils;


begin
  try
    abort;
  except
    on e: exception do
      begin
        var e := 1;
        writeln(e);
      end;
  end;
end.
