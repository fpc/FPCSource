{ %FAIL }
{ %EXPECTMSGS=3069 }
{ A [Weak] global interface variable is not passed to an out parameter of the
  interface type: the routine would leave a counted reference there that
  nothing releases. Delphi 13 accepts it; this is stricter. }
program tweak7;

{$mode delphi}
{$modeswitch prefixedattributes}

var
  [Weak] gFaint: IInterface;

procedure Give(out aRef: IInterface);
begin
  aRef := nil;
end;

begin
  Give(gFaint);
end.
