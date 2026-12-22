{ %NORUN }
{ %EXPECTMSGS=5025 }
{ %OPT=-vn }

{ an inline variable that is never used is reported like any local }
program tinlvar32;

{$mode delphi}
{$modeswitch inlinevars}

procedure p;
begin
  begin
    var i: longint;
  end;
end;

begin
  p;
end.
