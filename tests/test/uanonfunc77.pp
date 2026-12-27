unit uanonfunc77;

{$mode objfpc}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences}

interface

var
  initialized: boolean;

implementation

type
  tproc = reference to procedure(n: longint);
  tfunc = reference to function: longint;
  tfuncvar = function: longint;

var
  outer: tproc;
  inner, first, fromvar1, fromvar2: tfunc;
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
  outer := procedure(n: longint)
    begin
      inner := function: longint begin result := n end;
    end;
  outer(3);
  if inner() <> 3 then
    halt(2);
  first := function: longint begin result := 1 end;
  funcvar := @five;
  fromvar1 := funcvar;
  initialized := true;
finalization
  outer := procedure(n: longint)
    begin
      inner := function: longint begin result := n end;
    end;
  outer(4);
  if inner() <> 4 then
    halt(3);
  { another one in the same section, with a local variable }
  outer := procedure(n: longint)
    var
      count: longint;
    begin
      count := n;
      inner := function: longint begin inc(count); result := count end;
      inc(count, 10);
    end;
  outer(1);
  if (inner() <> 12) or (inner() <> 13) then
    halt(4);
  { the functions of the initialization are still valid }
  funcvar := @six;
  fromvar2 := funcvar;
  if (first() <> 1) or (fromvar1() <> 5) or (fromvar2() <> 6) then
    halt(5);
end.
