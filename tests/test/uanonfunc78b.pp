unit uanonfunc78b;

{$mode objfpc}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences}

interface

implementation

type
  tproc = reference to procedure(n: longint);
  tfunc = reference to function: longint;
  tfuncvar = function: longint;

var
  initialized: boolean;
  outer: tproc;
  inner, fromvar: tfunc;
  funcvar: tfuncvar;

function five: longint;
begin
  result := 5;
end;

function six: longint;
begin
  result := 6;
end;

initialization
  initialized := true;
  { creates the capturer that the finalization shares }
  funcvar := @five;
  fromvar := funcvar;
finalization
  if initialized then
    halt(1);
  funcvar := @six;
  fromvar := funcvar;
  if fromvar() <> 6 then
    halt(2);
  outer := procedure(n: longint)
    begin
      inner := function: longint begin result := n end;
    end;
  outer(4);
  if inner() <> 4 then
    halt(3);
end.
