{ A floating point parameter must survive the copy of a large value
  parameter that the callee makes through a helper call (aarch64-darwin). }
program tw41182;

type
  TArr63 = array[1..63] of Byte;
  TArr64 = array[1..64] of Byte;
  TArr256 = array[1..256] of Byte;

var
  Failed: Boolean = False;

procedure Check(const Name: string; Value, Expected: Double);
begin
  if Value <> Expected then
    begin
      WriteLn(Name, ': ', Value:5:2);
      Failed := True;
    end;
end;

procedure Test63(Value: Double; Param: TArr63);
begin
  Check('Test63', Value, 3.1416);
end;

procedure Test64(Value: Double; Param: TArr64);
begin
  Check('Test64', Value, 3.1416);
end;

procedure Test256(Value: Double; Param: TArr256);
begin
  Check('Test256', Value, 3.1416);
end;

procedure Test64Single(Value: Single; Param: TArr64);
begin
  Check('Test64Single', Value, Single(3.1416));
end;

procedure Test64Cdecl(Value: Double; Param: TArr64); cdecl;
begin
  Check('Test64Cdecl', Value, 3.1416);
end;

var
  Param63: TArr63;
  Param64: TArr64;
  Param256: TArr256;
begin
  FillChar(Param63, SizeOf(Param63), 1);
  FillChar(Param64, SizeOf(Param64), 1);
  FillChar(Param256, SizeOf(Param256), 1);
  Test63(3.1416, Param63);
  Test64(3.1416, Param64);
  Test256(3.1416, Param256);
  Test64Single(3.1416, Param64);
  Test64Cdecl(3.1416, Param64);
  if Failed then
    Halt(1);
  WriteLn('ok');
end.
