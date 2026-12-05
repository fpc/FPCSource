program tw42176;

{$mode objfpc}

uses
  SysUtils;

var
  value: Double;
  actual: Int64;

begin
  value := -9223372036854775808.0;

  try
    actual := Trunc(value);
  except
    on E: EInvalidOp do
    begin
      Writeln('FAIL: Trunc(-2^63) raised ', E.ClassName);
      Halt(1);
    end;
  end;

  if actual <> Low(Int64) then
  begin
    Writeln('FAIL: expected ', Low(Int64), ', got ', actual);
    Halt(1);
  end;

  Writeln('PASS: Trunc(-2^63) = ', actual);
end.
