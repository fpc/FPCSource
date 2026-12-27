unit uanonfunc77a;

{$mode objfpc}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences}

interface

implementation

type
  tproc = reference to procedure(n: longint);
  tfunc = reference to function: longint;

var
  outer: tproc;
  inner: tfunc;

finalization
  outer := procedure(n: longint)
    begin
      inner := function: longint begin result := n end;
    end;
  outer(5);
  if inner() <> 5 then
    halt(6);
end.
