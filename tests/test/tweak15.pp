{ %FAIL }
{ %EXPECTMSGS=5104 }
{ A class threadvar cannot hold an interface field of a record with the Weak
  attribute either (see tweak14). Delphi 13 accepts it; this is stricter. }
program tweak15;

{$mode delphi}
{$modeswitch prefixedattributes}

type
  TRec = record
    [Weak] Faint: IInterface;
  end;

  THolder = class
  public
    class threadvar Held: TRec;
  end;

begin
end.
