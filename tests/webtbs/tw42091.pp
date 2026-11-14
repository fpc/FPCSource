{ %OPT=-O2 }
{ https://gitlab.com/freepascal.org/fpc/source/-/issues/42091 }
{ A leaf routine that needs no frame pointer but saves callee-saved FP
  registers (d8/d9 on AArch64) must not restore SP from the frame pointer in
  its epilogue: FP still belongs to the caller. On aarch64-win64 the epilogue
  contained "mov sp,x29", so after the call the caller's SP pointed to its
  own frame record and its stack slots and saved registers were read from the
  wrong place. }
program tw42091;

{$mode objfpc}

type
  TKernel = function(x: double): double of object;

  TFilter = class
    function Filter(x: double): double;
  end;

{ the piecewise cubic of fcl-image's TMitchellInterpolation.Filter: enough
  live constants to need d8/d9, no calls, no locals on the stack }
function TFilter.Filter(x: double): double;
const
  B = 1.0 / 3.0;
  C = 1.0 / 3.0;
  P0 = (6.0 - 2.0 * B) / 6.0;
  P2 = (-18.0 + 12.0 * B + 6.0 * C) / 6.0;
  P3 = (12.0 - 9.0 * B - 6.0 * C) / 6.0;
  Q0 = (8.0 * B + 24.0 * C) / 6.0;
  Q1 = (-12.0 * B - 48.0 * C) / 6.0;
  Q2 = (6.0 * B + 30.0 * C) / 6.0;
  Q3 = (-B - 6.0 * C) / 6.0;
begin
  if x < -2.0 then
    Result := 0.0
  else if x < -1.0 then
    Result := Q0 - x * (Q1 - x * (Q2 - x * Q3))
  else if x < 0.0 then
    Result := P0 + x * x * (P2 - x * P3)
  else if x < 1.0 then
    Result := P0 + x * x * (P2 + x * P3)
  else if x < 2.0 then
    Result := Q0 + x * (Q1 + x * (Q2 + x * Q3))
  else
    Result := 0.0;
end;

{ keeps values in callee-saved registers and in stack slots across the call }
function Sum(Kernel: TKernel; n: integer): double;
var
  acc: array of double;
  i: integer;
  s: double;
begin
  SetLength(acc, n);
  for i := 0 to n - 1 do
    acc[i] := Kernel((i - n div 2) / (n / 4));
  s := 0;
  for i := 0 to n - 1 do
    s := s + acc[i];
  Result := s;
end;

var
  F: TFilter;
  r: double;
begin
  F := TFilter.Create;
  r := Sum(@F.Filter, 16);
  F.Free;
  { sum of the 16 samples of the kernel at (i-8)/4, i = 0..15: 4 (partition
    of unity); the untyped constants above are single precision, hence the
    tolerance. A wrong SP shows up as a crash or as a garbage sum; written
    so that a NaN fails as well. }
  if not (Abs(r - 4.0) <= 1e-5) then
  begin
    WriteLn('wrong result ', r);
    Halt(1);
  end;
  WriteLn('ok');
end.
