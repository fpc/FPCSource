{ %FAIL }
{ %EXPECTMSGS=3284 }
{ div between Currency and integer is not allowed, also on targets where Currency is an integer type }

var
  a, r: currency;
  i: longint;
begin
  a:=10;
  i:=3;
  r:=a div i;
end.
