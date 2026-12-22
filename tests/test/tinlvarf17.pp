{ %fail }
{ %expectmsgs=6039 }

{ a goto cannot jump past the declaration of a managed inline variable }
program tinlvarf17;

{$mode delphi}
{$modeswitch inlinevars}

label
  l;


begin
  goto l;
  begin
    var s: string := 'x';
  l:
    writeln(s);
  end;
end.
