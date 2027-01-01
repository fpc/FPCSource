program tinlvar36;

{$mode objfpc}
{$modeswitch inlinevars}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences}
{$modeswitch nestedprocvars}

{ inline variables of the main program that are used by an anonymous procedure which is called at
  once, by a function that such a procedure makes, and through a nested procedure variable }

type
  TFunc = reference to function: LongInt;
  TNested = procedure is nested;

var
  F: TFunc;
  P: TNested;

begin
  var N: LongInt := 7;

  procedure
  begin
    Inc(N);
  end();
  if N <> 8 then
    Halt(1);

  P := procedure
    begin
      Inc(N, 10);
    end;
  P();
  if N <> 18 then
    Halt(2);

  procedure
  begin
    F := function: LongInt
      begin
        Result := N;
      end;
  end();
  N := 20;
  if F() <> 20 then
    Halt(3);
  P();
  if F() <> 30 then
    Halt(4);

  { a function that uses a variable of the main program and one of the procedure }
  P := procedure
    begin
      var M: LongInt := N * 100;
      F := function: LongInt
        begin
          Inc(M);
          Result := M + N;
        end;
    end;
  P();
  N := 2;
  if (F() <> 3003) or (F() <> 3004) then
    Halt(5);
end.
