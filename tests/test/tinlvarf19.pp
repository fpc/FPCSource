{ %fail }
{ %expectmsgs=3208 }

{ the variable of a for var loop cannot be assigned in the loop }
program tinlvarf19;

{$mode delphi}

begin
  for var i := 1 to 3 do
    i := 5;
end.
