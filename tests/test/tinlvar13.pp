{ an inline variable with a name of 120 characters, captured by two anonymous functions: its
  hidden name, which a capturer field takes, must be an identifier the symbol tables can look
  up (a hidden name longer than one ended in "Duplicate identifier" and an internal error) }
program tinlvar13;

{$mode delphi}
{$modeswitch inlinevars}

procedure Run;
var
  P, Q: reference to procedure;
begin
  var abcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnop := 0;
  P := procedure begin
    Inc(abcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnop);
  end;
  Q := procedure begin
    Inc(abcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnop, 10);
  end;
  P();
  Q();
  if abcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnop <> 11 then
    Halt(1);
end;

begin
  Run;
end.
