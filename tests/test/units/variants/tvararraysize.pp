{ %skiptarget=qnx,wdosx,palmos,macosclassic,embedded,zxspectrum,msxdos,amstradcpc,ps1 }
{ A Variant array too large for its element count or its size in bytes to be held is refused,
  when it is created and when it is resized, as on win32 and win64. Elsewhere the count and the
  size were multiplied without a check, and wrapped. }
program tvararraysize;

{$mode objfpc}{$H+}

uses
  SysUtils, Variants;

var
  gFailed: Integer = 0;

procedure Check(aOk: Boolean; const aWhat: string);
begin
  if not aOk then
    begin
      WriteLn('FAILED: ', aWhat);
      Inc(gFailed);
    end;
end;

{ bounds of 65535 and more do not fit a 16-bit SizeInt }
{$if SizeOf(SizeInt) > 2}
procedure CreateTooLarge;
var
  lV: Variant;
begin
  { 2^65 bytes: four dimensions of 65536 elements and one of 2 }
  try
    lV := VarArrayCreate([0, 65535, 0, 65535, 0, 65535, 0, 65535, 0, 1], varByte);
    Check(False, 'create: an array of 2^65 bytes was made');
  except
    on E: EVariantArrayCreateError do
      ;
    on E: Exception do
      Check(False, 'create: raised ' + E.ClassName);
  end;
end;

{ as on Windows, the dimensions are counted from the last one to the first, and the count so far
  must fit at each step: an empty last dimension makes the count 0 at once, while an empty first
  one comes after two of 65536 and is refused }
procedure CreateEmpty;
var
  lV: Variant;
begin
  try
    lV := VarArrayCreate([0, 65535, 0, 65535, 0, -1], varByte);
    Check(VarArrayHighBound(lV, 1) = 65535, 'empty last: wrong bound');
  except
    on E: Exception do
      Check(False, 'empty last: raised ' + E.ClassName);
  end;
  try
    lV := VarArrayCreate([0, -1, 0, 65535, 0, 65535], varByte);
    Check(False, 'empty first: made');
  except
    on E: EVariantArrayCreateError do
      ;
    on E: Exception do
      Check(False, 'empty first: raised ' + E.ClassName);
  end;
end;

{ as on Windows for an array of bytes, a dimension's count is unsigned, the dimensions are counted
  from the last one to the first and the count so far must fit 32 bits: an empty dimension makes
  the array when those counted before it hold fewer than 2^32 elements, whatever those after it
  hold }
procedure CreateEmptyBesideLarge;
var
  lV: Variant;
begin
  try
    lV := VarArrayCreate([Low(Longint), 0, 0, -1], varByte);
    Check(VarArrayHighBound(lV, 2) = -1, 'large, empty last: wrong bound');
  except
    on E: Exception do
      Check(False, 'large, empty last: raised ' + E.ClassName);
  end;
  try
    lV := VarArrayCreate([0, -1, Low(Longint), 0], varByte);
    Check(VarArrayHighBound(lV, 1) = -1, 'empty first, large last: wrong bound');
  except
    on E: Exception do
      Check(False, 'empty first, large last: raised ' + E.ClassName);
  end;
  try
    lV := VarArrayCreate([0, -1, 0, 65535, 0, 65534], varByte);
    Check(VarArrayHighBound(lV, 1) = -1, 'empty first, 2^32 - 2^16 so far: wrong bound');
  except
    on E: Exception do
      Check(False, 'empty first, 2^32 - 2^16 so far: raised ' + E.ClassName);
  end;
  try
    lV := VarArrayCreate([0, -1, 0, 1, Low(Longint), 0], varByte);
    Check(False, 'empty first, 2^32 + 2 so far: made');
  except
    on E: EVariantArrayCreateError do
      ;
    on E: Exception do
      Check(False, 'empty first, 2^32 + 2 so far: raised ' + E.ClassName);
  end;
  try
    lV := VarArrayCreate([0, -1, 0, 65534, 0, 65536], varByte);
    Check(VarArrayHighBound(lV, 1) = -1, 'empty first, 2^32 - 1 so far: wrong bound');
  except
    on E: Exception do
      Check(False, 'empty first, 2^32 - 1 so far: raised ' + E.ClassName);
  end;
  try
    lV := VarArrayCreate([Low(Longint), -1, 0, -1], varByte);
    Check(VarArrayHighBound(lV, 2) = -1, '2^31, empty last: wrong bound');
  except
    on E: Exception do
      Check(False, '2^31, empty last: raised ' + E.ClassName);
  end;
  try
    lV := VarArrayCreate([0, 1, Low(Longint), 0, 0, -1], varByte);
    Check(VarArrayHighBound(lV, 3) = -1, '2, large, empty last: wrong bound');
  except
    on E: Exception do
      Check(False, '2, large, empty last: raised ' + E.ClassName);
  end;
end;

{ such an array copied, resized and cleared: its count so far passes High(Integer) before the empty dimension makes it
  0 }
procedure UseEmptyBesideLarge;
var
  lV, lW: Variant;
begin
  try
    lV := VarArrayCreate([0, -1, 0, 65535, 0, 0], varByte);
    VarArrayRedim(lV, 65534);
    Check(VarArrayHighBound(lV, 3) = 65534, 'use: the resize has a wrong bound');
    lW := lV;
    Check(VarArrayHighBound(lW, 3) = 65534, 'use: the copy has a wrong bound');
    lW := Unassigned;
    try
      VarArrayRedim(lV, 65535);
      Check(False, 'use: resized to 2^32 so far');
    except
      on E: EVariantOutOfMemoryError do
        Check(VarArrayHighBound(lV, 3) = 65534, 'use: the refused resize changed the bound');
    end;
    lV := Unassigned;
    Check(VarIsEmpty(lV), 'use: not cleared');
  except
    on E: Exception do
      Check(False, 'use: raised ' + E.ClassName);
  end;
end;
{$endif}

{$if SizeOf(SizeInt) > 2}
procedure RedimTooLarge;
var
  lV: Variant;
  lRaised: Boolean;
begin
  { 2^20 x 2 bytes, resized to 2^20 x 2^28 bytes (2^48): without a check the size wrapped to 0 }
  lV := VarArrayCreate([0, 1048575, 0, 1], varByte);
  lV[1048575, 1] := 7;
  lRaised := False;
  try
    VarArrayRedim(lV, 268435455);
    Check(False, 'redim: an array of 2^48 bytes was made');
  except
    on E: EVariantOutOfMemoryError do
      lRaised := True;
    on E: Exception do
      Check(False, 'redim: raised ' + E.ClassName);
  end;
  if lRaised then
    begin
      Check(VarArrayHighBound(lV, 2) = 1, 'redim: the bound changed');
      Check(lV[1048575, 1] = 7, 'redim: an element changed');
      Check(TVarData(lV).VArray^.LockCount = 0, 'redim: the array was left locked');
      VarArrayRedim(lV, 2);
      Check(VarArrayHighBound(lV, 2) = 2, 'redim: the array cannot be resized afterwards');
    end
  else
    { forget the array whose size wrapped; its bounds claim memory it does not have }
    TVarData(lV).VType := varEmpty;
end;
{$endif}

{$if SizeOf(SizeInt) = 4}
procedure CreateBytesTooLarge;
var
  lV: Variant;
begin
  { 2^29 elements of 8 bytes: the count fits, the size (2^32) does not }
  try
    lV := VarArrayCreate([0, 536870911], varDouble);
    Check(False, 'create: an array of 2^32 bytes was made');
  except
    on E: EVariantArrayCreateError do
      ;
    on E: Exception do
      Check(False, 'create: raised ' + E.ClassName);
  end;
end;
{$endif}

begin
{$if SizeOf(SizeInt) > 2}
  CreateTooLarge;
  CreateEmpty;
  CreateEmptyBesideLarge;
  UseEmptyBesideLarge;
  RedimTooLarge;
{$endif}
{$if SizeOf(SizeInt) = 4}
  CreateBytesTooLarge;
{$endif}
  if gFailed <> 0 then
    Halt(1);
  WriteLn('ok');
end.
