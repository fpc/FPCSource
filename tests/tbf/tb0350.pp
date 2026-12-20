{ %FAIL }
{ %EXPECTMSGS=3284 }
{ mod on Currency is not allowed, also on targets where Currency is an integer type }

var
  a, b, r: currency;
begin
  a:=10;
  b:=3;
  r:=a mod b;
end.
