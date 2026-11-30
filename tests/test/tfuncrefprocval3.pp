{ %FAIL }
{ %EXPECTMSGS=4131 }
{ a field of a nested procedure type cannot be converted to a function
  reference: the conversion is refused with its message, not an internal
  error }
program tfuncrefprocval3;

{$mode objfpc}
{$modeswitch functionreferences}
{$modeswitch nestedprocvars}

type
  TNested = procedure is nested;
  TRef = reference to procedure;

  TRec = record
    N: TNested;
  end;

procedure Outer;
var
  lRec: TRec;
  lRef: TRef;

  procedure Inner;
  begin
  end;

begin
  lRec.N := @Inner;
  lRef := lRec.N;
  lRef();
end;

begin
  Outer;
end.
