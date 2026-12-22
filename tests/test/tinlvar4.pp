{ %opt=-Seh -vh }

{ inline variables: the initialization and finalization the compiler adds for them raise no
  hint of their own }
program tinlvar4;

{$mode delphi}
{$modeswitch inlinevars}

function p(n: longint): longint;
begin
  begin
    var s: string := 'a';
    var t: string;
    t := s + 'b';
    result := length(t);
  end;
  try
    raise tobject.create;
  except
    var u: string := 'c';
    var w: string;
    var unused: string;
    w := u;
    result := result + length(w);
  end;
  for var i := 1 to n do
    begin
      var x: string;
      x := 'd';
      result := result + length(x);
    end;
end;

begin
  if p(2) <> 5 then
    halt(1);
  writeln('ok');
end.
