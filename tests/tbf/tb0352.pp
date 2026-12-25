{ %FAIL }
{ %EXPECTMSGS=3284 }
{ mod between integer and Currency is not allowed, also on targets where Currency is an integer type }

var
  a, r: currency;
  i: longint;
begin
  a:=3;
  i:=10;
  r:=i mod a;
end.
