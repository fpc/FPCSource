{ %fail }
{ %expectmsgs=3383 }

{ outside the Delphi modes an inline variable cannot be the single statement of an "on .. do" }
program tinlvarf93;

{$mode objfpc}
{$modeswitch inlinevars}

uses
  sysutils;

begin
  try
    abort;
  except
    on e: exception do var i := 1;
  end;
end.
