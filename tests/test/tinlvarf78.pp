{ %fail }
{ %expectmsgs=5000 }

{ an inline variable takes no "public name", also not after the semicolon }
program tinlvarf78;

{$mode objfpc}
{$modeswitch inlinevars}

procedure Test;
begin
  var x: LongInt;
  public name 'foo';
end;

begin
  Test;
end.
