{ %FAIL }
{ %EXPECTMSGS=3069 }
{ An [Unsafe] interface field stays one behind a cast to an ancestor
  interface: it is not passed to a var parameter, here the second
  parameter of a method. Delphi 13 refuses it too (E2033). }
program tunsafe5;

{$mode delphi}
{$modeswitch prefixedattributes}

type
  IPing = interface
    ['{2B9C1D0E-5F6A-4B7C-8D9E-0A1B2C3D4E61}']
  end;

  THolder = class
  public
    [Unsafe] Loose: IPing;
    procedure Take(aNumber: LongInt; var aRef: IInterface);
  end;

procedure THolder.Take(aNumber: LongInt; var aRef: IInterface);
begin
  aRef := nil;
end;

var
  gHolder: THolder;
begin
  gHolder := THolder.Create;
  gHolder.Take(1, IInterface(gHolder.Loose));
end.
