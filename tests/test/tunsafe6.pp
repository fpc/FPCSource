{ %FAIL }
{ %EXPECTMSGS=3069 }
{ An [Unsafe] static array field is not passed to a var open array
  parameter of interfaces: the routine would count its elements. Delphi 13
  accepts it; this is stricter. }
program tunsafe6;

{$mode delphi}
{$modeswitch prefixedattributes}

type
  THolder = class
  public
    [Unsafe] Fixed: array[0..1] of IInterface;
  end;

procedure ClearAll(var aRefs: array of IInterface);
begin
  aRefs[0] := nil;
end;

var
  gHolder: THolder;
begin
  gHolder := THolder.Create;
  ClearAll(gHolder.Fixed);
end.
