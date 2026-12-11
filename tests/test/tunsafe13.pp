{ %FAIL }
{ %EXPECTMSGS=3069 }
{ An [Unsafe] local interface variable is not passed to an out parameter of
  the interface type: the routine would count it. Delphi 13 refuses it too
  (E2033). }
program tunsafe13;

{$mode delphi}
{$modeswitch prefixedattributes}

procedure Take(out aRef: IInterface);
begin
  aRef := nil;
end;

procedure Use;
var
  [Unsafe] lLoose: IInterface;
begin
  lLoose := nil;
  Take(lLoose);
end;

begin
  Use;
end.
