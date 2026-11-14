{ %FAIL }
{ %EXPECTMSGS=5104 }
{ A thread variable cannot hold an interface field of a record with the Weak
  attribute: a thread's variables are not finalized when it ends, so the
  reference would stay known to the run-time library after its storage.
  Delphi 13 accepts it; this is stricter. }
program tweak14;

{$mode delphi}
{$modeswitch prefixedattributes}

type
  TRec = record
    [Weak] Faint: IInterface;
  end;

threadvar
  tHeld: TRec;

begin
end.
