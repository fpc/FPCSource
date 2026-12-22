{ %NORUN }
{ %EXPECTMSGS=5025 }
{ %OPT=-vn }
{ a managed inline variable of an exception handler that is never used is reported }
program tinlvar26;

{$mode delphi}
{$modeswitch inlinevars}

procedure Run;
begin
  try
    raise TObject.Create;
  except
    var S: string;
    raise;
  end;
end;

begin
  Run;
end.