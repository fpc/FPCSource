{ %FAIL }
{ %EXPECTMSGS=3069 }
{ An [Unsafe] interface field is not passed to a var parameter of the
  interface type: the routine would count it. Delphi 13 refuses it too
  (E2033). }
program tunsafe3;

{$mode delphi}
{$modeswitch prefixedattributes}

type
  THolder = class
  public
    [Unsafe] Loose: IInterface;
  end;

procedure Take(var aRef: IInterface);
begin
  aRef := nil;
end;

var
  gHolder: THolder;
begin
  gHolder := THolder.Create;
  Take(gHolder.Loose);
end.
