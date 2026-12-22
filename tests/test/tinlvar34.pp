{ %NORUN }
{ %EXPECTMSGS=5027 }
{ %OPT=-vn }

{ a managed inline variable that is only assigned is reported like any local }
program tinlvar34;

{$mode delphi}
{$modeswitch inlinevars}

procedure p;
begin
  begin
    var s: string := 'x';
  end;
end;

begin
  p;
end.
