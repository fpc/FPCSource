{ %FAIL }
{ %EXPECTMSGS=4054 }
{ an explicit typecast of currency to an ordinal type of another size is not
  possible, also on targets where currency is an integer type }

var
  c: currency;
  l: longint;
begin
  c:=1;
  l:=Longint(c);
end.
