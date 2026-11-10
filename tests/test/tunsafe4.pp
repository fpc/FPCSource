{ %FAIL }
{ %EXPECTMSGS=3069 }
{ An element of an [Unsafe] static array field is not passed to an out
  parameter of the interface type: the caller would release it first.
  Delphi 13 refuses it too (E2033). }
program tunsafe4;

{$mode delphi}
{$modeswitch prefixedattributes}

type
  THolder = class
  public
    [Unsafe] Fixed: array[0..1] of IInterface;
  end;

procedure Take(out aRef: IInterface);
begin
  aRef := nil;
end;

var
  gHolder: THolder;
begin
  gHolder := THolder.Create;
  Take(gHolder.Fixed[1]);
end.
