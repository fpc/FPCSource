{ %fail }
{ %expectmsgs=4052 }

{ an inline constant is not a constant expression in mode delphiunicode either }
program tinlvarf61;

{$mode delphiunicode}

begin
  const n = 5;
  case paramcount of
    n: writeln(n);
  end;
end.
