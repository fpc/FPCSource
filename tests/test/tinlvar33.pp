{ %NORUN }
{ %EXPECTMSGS=5025 }
{ %OPT=-vn }

{ the initialization and finalization of a managed inline variable are no use of it }
program tinlvar33;

{$mode delphi}
{$modeswitch inlinevars}

procedure p;
begin
  begin
    var s: string;
  end;
end;

begin
  p;
end.
