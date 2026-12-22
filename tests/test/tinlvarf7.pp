{ %FAIL }
{ %EXPECTMSGS=6039 }
{ a jump back over the declaration of a managed inline variable that an anonymous function uses,
  which its block does not finalize }
program tinlvarf7;

{$mode delphi}
{$modeswitch inlinevars}
{$goto on}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences}

type
  TProc = reference to procedure;

procedure Run;
label
  L;
var
  P: TProc;
begin
L:
  var S: string := 'a';
  P := procedure
    begin
      S := S + 'b';
    end;
  P();
  if S = 'b' then
    goto L;
end;

begin
  Run;
end.