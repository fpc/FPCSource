{ %FAIL }
{ %EXPECTMSGS=3069 }
{ An [Unsafe] interface variable is not passed to a var parameter of the
  interface type through Aligned either: the routine would count it. Delphi
  has no Aligned; it refuses the same call without it (E2033). }
program tunsafe15;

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
  Take(Aligned(lLoose));
end;

begin
  Use;
end.
