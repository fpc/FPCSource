{ Tests of TMarshal and TMarshaller. }
unit utmarshal;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}
{$codepage utf8}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, punit, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

// Checks a string
procedure Expect(const aActual,aExpected,aName : String); overload;

begin
  AssertEquals(aName,aExpected,aActual);
end;


// Checks a UnicodeString
procedure ExpectU(const aActual,aExpected : UnicodeString; const aName : String);

begin
  AssertEquals(aName,aExpected,aActual);
end;


// Checks the bytes at aActual
procedure Expect(aActual : Pointer; const aExpected : Array of Byte; const aName : String); overload;

var
  I : Integer;
  lActual,lExpected : String;

begin
  lActual:='';
  lExpected:='';
  for I:=0 to High(aExpected) do
    begin
    lActual:=lActual+' '+IntToHex(PByte(aActual)[I],2);
    lExpected:=lExpected+' '+IntToHex(aExpected[I],2);
    end;
  AssertEquals(aName,lExpected,lActual);
end;


const
  ShiftJIS = 932;
  SjJaA: array[0 .. 1] of byte = ($82, $A0); // Bytes of あ in Shift JIS.
  SjJaKa: array[0 .. 1] of byte = ($82, $A9); // Bytes of か in Shift JIS.
  Utf8JaA: array[0 .. 2] of byte = ($E3, $81, $82); // Bytes of あ in UTF-8.
  Utf8JaKa: array[0 .. 2] of byte = ($E3, $81, $8B); // Bytes of か in UTF-8.
  Utf16JaA: array[0 .. 1] of byte = {$ifdef endian_little} ($42, $30) {$else} ($30, $42) {$endif}; // Bytes of あ in UTF-16.
  Utf16JaKa: array[0 .. 1] of byte = {$ifdef endian_little} ($4B, $30) {$else} ($30, $4B) {$endif}; // Bytes of か in UTF-16.

// Returns the bytes of a and b
function Concat(const a, b: array of byte): specialize TArray<byte>;

begin
  result := nil;
  SetLength(result, length(a) + length(b));
  Move(a[0], result[0], length(a));
  Move(b[0], result[length(a)], length(b));
end;


// Returns n bytes at mem
function MemBytes(mem: pointer; n: NativeInt): specialize TArray<byte>;

begin
  result := nil;
  SetLength(result, n);
  Move(mem^, result[0], n);
end;


procedure TestTMarshal;

var
  pw, pw2, pfa, pfs: TPtrWrapper;
  i: Integer;
  ptrVal: pointer;
  i32arr: specialize TArray<longint>;
  us, us2: unicodestring;

begin
  pw := TPtrWrapper.NilValue;
  pw2 := TPtrWrapper.NilValue;
  pfa := TPtrWrapper.NilValue;
  pfs := TPtrWrapper.NilValue;

  try
    pw := TMarshal.AllocMem(19 + sizeof(pointer));
    TMarshal.WriteByte(pw, 4, $1);
    TMarshal.WriteInt16(pw, 5, NtoLE($2345));
    TMarshal.WriteInt32(pw, 7, NtoLE($6789ABCD));
    TMarshal.WriteInt64(pw, 11, NtoLE(int64($EF00112233445566)));

    // Create a nontrivial pointer value...
    NativeUint(ptrVal) := 0;
    for i := 0 to sizeof(pointer) - 1 do
      NativeUint(ptrVal) := NativeUint(ptrVal) shl 8 or NativeUint(1 + i);

    TMarshal.WritePtr(pw, 19, TPtrWrapper.Create(ptrVal));

    pw2 := TMarshal.ReallocMem(pw, 100);
    pw := TPtrWrapper.NilValue;
    Expect(pw2.ToPointer, Concat([0, 0, 0, 0, $1, $45, $23, $CD, $AB, $89, $67, $66, $55, $44, $33, $22, $11, $00, $EF], MemBytes(@ptrVal, sizeof(ptrVal))),
      'TMarshal.AllocMem/WriteByte/Int16/Int32/Int64/Ptr/ReallocMem');

    Expect(IntToHex(TMarshal.ReadByte(pw2, 4), 2), '01', 'ReadByte');
    Expect(IntToHex(LEtoN(TMarshal.ReadInt16(pw2, 5)), 4), '2345', 'ReadInt16');
    Expect(IntToHex(LEtoN(TMarshal.ReadInt32(pw2, 7)), 8), '6789ABCD', 'ReadInt32');
    Expect(IntToHex(LEtoN(TMarshal.ReadInt64(pw2, 11)), 16), 'EF00112233445566', 'ReadInt64');
    Expect(IntToHex(TMarshal.ReadPtr(pw2, 19).ToInteger, sizeof(pointer) * 2), IntToHex(NativeUint(ptrVal), sizeof(pointer) * 2), 'ReadPtr');

    pw := TMarshal.AllocMem(19);
    TMarshal.Move(pw2, pw, 19);
    Expect(pw.ToPointer, [0, 0, 0, 0, $1, $45, $23, $CD, $AB, $89, $67, $66, $55, $44, $33, $22, $11, $00, $EF], 'Move');

    i32arr := nil;
    SetLength(i32arr, 4);
    i32arr[0] := NtoLE(longint($11223344));
    i32arr[1] := NtoLE(longint($55667788));
    i32arr[2] := NtoLE(longint($99AABBCC));
    i32arr[3] := NtoLE(longint($DDEEFF00));
    TMarshal.Copy(i32arr, 1, pw, 2);
    Expect(pw.ToPointer, [$88, $77, $66, $55, $CC, $BB, $AA, $99, $AB, $89, $67, $66, $55, $44, $33, $22, $11, $00, $EF], 'Copy(Int32[] -> TPtrWrapper)');
    TMarshal.FreeMem(pw);
    pw := TPtrWrapper.NilValue;

    pw := TMarshal.AllocStringAsAnsi('あか', ShiftJIS);
    Expect(pw.ToPointer, Concat(Concat(SjJaA, SjJaKa), [0]), 'AllocStringAsAnsi');
    TMarshal.FreeMem(pw);
    pw := TPtrWrapper.NilValue;

    pw := TMarshal.AllocStringAsUnicode('あか');
    Expect(pw.ToPointer, Concat(Concat(Utf16JaA, Utf16JaKa), [0, 0]), 'AllocStringAsUnicode');
    TMarshal.FreeMem(pw);
    pw := TPtrWrapper.NilValue;

    pw := TMarshal.AllocStringAsUtf8('あか');
    Expect(pw.ToPointer, Concat(Concat(Utf8JaA, Utf8JaKa), [0]), 'AllocStringAsUtf8');
    TMarshal.FreeMem(pw);
    pw := TPtrWrapper.NilValue;

    pfa := TMarshal.specialize FixArray<longint>(i32arr);
    i32arr := nil;
    Expect(pfa.ToPointer, [$44, $33, $22, $11, $88, $77, $66, $55, $CC, $BB, $AA, $99, $00, $FF, $EE, $DD], 'FixArray');
    TMarshal.specialize UnfixArray<longint>(pfa);
    pfa := TPtrWrapper.NilValue;

    us := 'h' + unicodestring(IntToStr(random(0)));
    us2 := us;
    pfs := TMarshal.FixString(us2);
    PWideChar(Pointer(us))[0] := 'q';
    Expect(pfs.ToPointer, [LEtoN(smallint('h')) and $FF, LEtoN(smallint('h')) shr 8, LEtoN(smallint('0')) and $FF, LEtoN(smallint('0')) shr 8], 'FixString');
    TMarshal.UnfixString(pfs);
    pfs := TPtrWrapper.NilValue;

    FillChar(pw2.ToPointer^, 8, $EE);

    TMarshal.WriteStringAsAnsi(pw2, 2, 'あか', 4, ShiftJIS);
    Expect(pw2.ToPointer, [$EE, $EE, SjJaA[0], SjJaA[1], SjJaKa[0], SjJaKa[1], $EE, $EE], 'WriteStringAsAnsi(max=4)');
    TMarshal.WriteStringAsAnsi(pw2, 2, 'あか', -1, ShiftJIS);
    Expect(pw2.ToPointer, [$EE, $EE, SjJaA[0], SjJaA[1], SjJaKa[0], SjJaKa[1], 0, $EE], 'WriteStringAsAnsi(max=-1)');
    TMarshal.WriteStringAsAnsi(pw2, 7, 'あか', 0, ShiftJIS);
    Expect(pw2.ToPointer, [$EE, $EE, SjJaA[0], SjJaA[1], SjJaKa[0], SjJaKa[1], 0, $EE], 'WriteStringAsAnsi(max=0)');

    ExpectU(TMarshal.ReadStringAsAnsi(ShiftJIS, TPtrWrapper.Create(pw2.ToInteger + 2), -1), 'あか', 'ReadStringAsAnsi(Len = -1)');
    ExpectU(TMarshal.ReadStringAsAnsi(ShiftJIS, TPtrWrapper.Create(pw2.ToInteger + 2), 2), 'あ', 'ReadStringAsAnsi(Len = 2)');

    FillChar(pw2.ToPointer^, 9, $EE);
    TMarshal.WriteStringAsUnicode(pw2, 2, 'あか', 1);
    Expect(pw2.ToPointer, [$EE, $EE, Utf16JaA[0], Utf16JaA[1], $EE, $EE, $EE, $EE, $EE], 'WriteStringAsUnicode(max=1)');
    TMarshal.WriteStringAsUnicode(pw2, 2, 'あか', 2);
    Expect(pw2.ToPointer, [$EE, $EE, Utf16JaA[0], Utf16JaA[1], Utf16JaKa[0], Utf16JaKa[1], $EE, $EE, $EE], 'WriteStringAsUnicode(max=2)');
    FillChar(pw2.ToPointer^, 8, $EE);
    TMarshal.WriteStringAsUnicode(pw2, 2, 'あか', -1);
    Expect(pw2.ToPointer, [$EE, $EE, Utf16JaA[0], Utf16JaA[1], Utf16JaKa[0], Utf16JaKa[1], 0, 0, $EE], 'WriteStringAsUnicode(max=-1)');
    TMarshal.WriteStringAsUnicode(pw2, 8, 'あか', 0);
    Expect(pw2.ToPointer, [$EE, $EE, Utf16JaA[0], Utf16JaA[1], Utf16JaKa[0], Utf16JaKa[1], 0, 0, $EE], 'WriteStringAsUnicode(max=0)');

    ExpectU(TMarshal.ReadStringAsUnicode(TPtrWrapper.Create(pw2.ToInteger + 2), -1), 'あか', 'ReadStringAsUnicode(Len = -1)');
    ExpectU(TMarshal.ReadStringAsUnicode(TPtrWrapper.Create(pw2.ToInteger + 2), 1), 'あ', 'ReadStringAsUnicode(Len = 1)');

    FillChar(pw2.ToPointer^, 10, $EE);
    TMarshal.WriteStringAsUtf8(pw2, 2, 'あか', 6);
    Expect(pw2.ToPointer, [$EE, $EE, Utf8JaA[0], Utf8JaA[1], Utf8JaA[2], Utf8JaKa[0], Utf8JaKa[1], Utf8JaKa[2], $EE, $EE], 'WriteStringAsUtf8(max=6)');
    TMarshal.WriteStringAsUtf8(pw2, 2, 'あか', -1);
    Expect(pw2.ToPointer, [$EE, $EE, Utf8JaA[0], Utf8JaA[1], Utf8JaA[2], Utf8JaKa[0], Utf8JaKa[1], Utf8JaKa[2], 0, $EE], 'WriteStringAsUtf8(max=-1)');

    ExpectU(TMarshal.ReadStringAsUtf8(TPtrWrapper.Create(pw2.ToInteger + 2), -1), 'あか', 'ReadStringAsUtf8(Len = -1)');

    ExpectU(TMarshal.ReadStringAsUtf8(TPtrWrapper.Create(pw2.ToInteger + 2), 3), 'あ', 'ReadStringAsUtf8(Len = 3)');

  finally
    TMarshal.UnfixString(pfs);
    TMarshal.specialize UnfixArray<longint>(pfa);
    TMarshal.FreeMem(pw2);
    TMarshal.FreeMem(pw);
  end;
end;


var
  OrigMgr: TMemoryManager;
  TrackedPointers: array[0 .. 1] of pointer;

// Clears the freed pointers in TrackedPointers
function TrackedFreeMem(ptr: pointer): PtrUInt;

var
  i: Integer;

begin
  for i := 0 to High(TrackedPointers) do
    if TrackedPointers[i] = ptr then TrackedPointers[i] := nil;
  result := OrigMgr.FreeMem(ptr);
end;


procedure TestRealloc;

var
  m: TMarshaller;
  c: TPtrWrapper;
  oldcv: pointer;
  csz: NativeInt;
  newMgr: TMemoryManager;

begin
  m.AllocMem(5);
  m.AllocMem(6);
  csz := 7;
  c := m.AllocMem(csz);
  oldcv := c.ToPointer;
  repeat
    csz := 2 * csz;
    c := m.ReallocMem(c, csz);
  until c.ToPointer <> oldcv;

  newMgr.FreeMem := nil;
  GetMemoryManager(newMgr);
  OrigMgr := newMgr;
  newMgr.FreeMem := @TrackedFreeMem;
  SetMemoryManager(newMgr);
  try
    TrackedPointers[0] := oldcv;
    TrackedPointers[1] := c.ToPointer;
    m.Flush;
    AssertNotNull('TMarshaller does not free the old pointer passed to ReallocMem',TrackedPointers[0]);
    AssertNull('TMarshaller frees the new pointer of ReallocMem',TrackedPointers[1]);
  finally
    SetMemoryManager(OrigMgr);
  end;
end;


procedure TestAllocString;

var
  m: TMarshaller;

begin
  Expect(m.AllocStringAsAnsi('あか', ShiftJIS).ToPointer, Concat(Concat(SjJaA, SjJaKa), [0]), 'AllocStringAsAnsi');
  Expect(m.AllocStringAsUnicode('あか').ToPointer, Concat(Concat(Utf16JaA, Utf16JaKa), [0, 0]), 'AllocStringAsUnicode');
end;


procedure TestInOutString;

var
  m: TMarshaller;
  sba, sbb: TUnicodeStringBuilder;

begin
  sba := nil; sbb := nil;
  try
    sba := TUnicodeStringBuilder.Create('ikai wa');
    sbb := TUnicodeStringBuilder.Create('fukashin atorakushon');

    TMarshal.WriteStringAsUnicode(m.InString(sba, 10), 'IKAI', -1);
    TMarshal.WriteStringAsUnicode(m.InOutString(sbb, 10), 'FUKASHIN', -1);

    ExpectU(sba.ToString, 'ikai wa', 'InString (pending)');
    ExpectU(sbb.ToString, 'fukashin atorakushon', 'InOutString (pending)');

    m.Flush;

    ExpectU(sba.ToString, 'IKAI', 'InString');
    ExpectU(sbb.ToString, 'FUKASHIN', 'InOutString');
  finally
    sba.Free; sbb.Free;
  end;
end;


procedure TestTMarshaller;

var
  lUsed : NativeUInt;

begin
  lUsed:=GetHeapStatus.TotalAllocated;
  TestRealloc;
  TestAllocString;
  TestInOutString;
  AssertTrue('TMarshaller releases its memory',GetHeapStatus.TotalAllocated=lUsed);
end;


begin
  SysUtilsTest('Marshal',@TestTMarshal);
  SysUtilsTest('Marshaller',@TestTMarshaller);
end.
