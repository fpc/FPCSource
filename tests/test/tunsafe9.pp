{ %FAIL }
{ %EXPECTMSGS=3069 }
{ An [Unsafe] local interface variable is not passed to a var parameter of
  the interface type: the routine would count it. Delphi 13 refuses it too
  (E2033). }
program tunsafe9;

{$mode delphi}
{$modeswitch prefixedattributes}

procedure Take(var aRef: IInterface);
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
