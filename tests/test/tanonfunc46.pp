{ %FAIL }
{ %SCANMESSAGES=5099 }

program tanonfunc46;

{$mode objfpc}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences}

{ var parameters can't be captured }

type
  TProc = reference to procedure;

procedure Test(var aArg: LongInt);
var
  p: TProc;
begin
  p := procedure
       begin
         aArg := 42; { @msg=5099 }
       end;
end;

{ nor if only a nested routine of the anonymous function uses it }
procedure TestNested(var aArg: LongInt);
var
  p: TProc;
begin
  p := procedure
         procedure Nested;
         begin
           aArg := 42; { @msg=5099 }
         end;
       begin
         Nested;
       end;
end;

begin

end.
