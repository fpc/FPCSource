{ %NORUN }

program tw40425;

{$mode objfpc}
{$modeswitch implicitfunctionspecialization}

generic procedure ArraysEqual<T>(const a: array of T);
begin
end;

generic procedure ToString<T>(const a: array of T);
begin
end;

generic procedure SomethingElse<T>(const a: array of T);
begin
end;

generic procedure Verify<T>(const a: array of T);
begin
  ArraysEqual(a);
  ToString(a);
  SomethingElse(a);
end;

begin
  Verify([]);
  Verify([1, 2, 3]);
end.
