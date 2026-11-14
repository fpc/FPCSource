{ %FAIL }
{ %EXPECTMSGS=3069 }
{ An interface field of a record with the Weak attribute is not passed to a
  var parameter of the interface type: the routine would count it, and what
  it stores there would not be known as a weak reference. Delphi 13 accepts
  it; this is stricter. }
program tweak12;

{$mode delphi}
{$modeswitch prefixedattributes}

type
  TRec = record
    [Weak] Faint: IInterface;
  end;

procedure Take(var aRef: IInterface);
begin
  aRef := nil;
end;

var
  gRec: TRec;
begin
  Take(gRec.Faint);
end.
