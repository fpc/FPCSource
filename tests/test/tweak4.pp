{ %FAIL }
{ %EXPECTMSGS=3069 }
{ A [Weak] interface field is not passed to an out parameter of the
  interface type. Delphi 13 accepts it; this is stricter. }
program tweak4;

{$mode delphi}
{$modeswitch prefixedattributes}

type
  THolder = class
  public
    Other: IInterface;
    [Weak] Faint: IInterface;
  end;

procedure Give(aNumber: LongInt; out aRef: IInterface);
begin
  aRef := nil;
end;

var
  gHolder: THolder;
begin
  gHolder := THolder.Create;
  Give(1, gHolder.Faint);
end.
