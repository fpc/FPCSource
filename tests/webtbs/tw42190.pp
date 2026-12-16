program tw42190;

{$mode objfpc}

uses
  SysUtils;

const
  TwoPow63Bits: qword = $43E0000000000000;

function TruncValue(const aX: Double): Int64; noinline;

begin
  Result := Trunc(aX);
end;


var
  lValue: Double;
  lResult: Int64;

begin
  Move(TwoPow63Bits, lValue, SizeOf(lValue));
  try
    lResult := TruncValue(lValue);
    Writeln('FAIL: Trunc(+2^63) returned ', lResult, ' instead of raising EInvalidOp');
    Halt(1);
  except
    on E: EInvalidOp do
      Writeln('PASS: Trunc(+2^63) raised EInvalidOp');
  end;
end.
