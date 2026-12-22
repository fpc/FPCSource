{ %FAIL }
{ %EXPECTMSGS=5002 }
{ an inline variable of a unit's initialization cannot have the name of a declaration of the
  unit, also of its interface (as in Delphi 13.2) }
unit tinlvarf3;

{$mode delphi}
{$modeswitch inlinevars}

interface

var
  Counter: Integer;

implementation

initialization
  begin
    var Counter := 1;
    if Counter = 1 then
      Halt(1);
  end;
end.
