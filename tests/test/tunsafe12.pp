{ %FAIL }
{ %EXPECTMSGS=3069 }
{ An [Unsafe] global interface variable is not passed to a var parameter of
  the interface type: the routine would count it. Delphi 13 refuses it too
  (E2033). }
program tunsafe12;

{$mode delphi}
{$modeswitch prefixedattributes}

var
  [Unsafe] gLoose: IInterface;

procedure Take(var aRef: IInterface);
begin
  aRef := nil;
end;

begin
  Take(gLoose);
end.
