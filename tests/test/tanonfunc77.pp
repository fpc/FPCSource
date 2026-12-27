program tanonfunc77;

{$mode objfpc}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences}

{ an anonymous function inside another one that is written in the main program
  captures the parameters and local variables of the outer one. The units test the
  initialization and the finalization of one unit, and a unit that has only a
  finalization }

uses
  uanonfunc77, uanonfunc77a;

type
  tproc = reference to procedure(n: longint);
  tfunc = reference to function: longint;
  tnested = reference to function(n: longint): tfunc;

var
  outer: tproc;
  inner, first, second: tfunc;
  nested: tnested;

begin
  { a parameter }
  outer := procedure(n: longint)
    begin
      inner := function: longint begin result := n end;
    end;
  outer(7);
  first := inner;
  outer(8);
  second := inner;
  if (first() <> 7) or (second() <> 8) then
    halt(1);

  { a local variable, which both functions change }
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
    halt(2);

  { two levels }
  nested := function(n: longint): tfunc
    begin
      result := function: longint
        var
          f: tfunc;
        begin
          f := function: longint begin result := n * 2 end;
          result := f() + n;
        end;
    end;
  first := nested(5);
  second := nested(6);
  if (first() <> 15) or (second() <> 18) then
    halt(3);

  if not initialized then
    halt(4);
end.
