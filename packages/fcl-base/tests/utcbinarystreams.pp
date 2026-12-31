unit utcBinaryStreams;

{ TBinaryWriter writes numbers in little endian order, characters in the encoding and a string
  behind the count of its bytes, and TBinaryReader reads them back; the bytes are those of
  Delphi. A character of several bytes can be read alone, which Delphi refuses }

{$mode objfpc}{$H+}
{$codepage utf8}

interface

procedure RegisterTests;

implementation

uses
{$ifdef unix}
  cwstring,
{$endif}
  Classes, SysUtils, punit, StreamEx;

const
  Euro = unicodestring(widechar($20AC));
  Smile = unicodestring(widechar($D83D)) + widechar($DE00);

var
  Stream: TMemoryStream;
  Writer: TBinaryWriter;
  Reader: TBinaryReader;
  OldCodePage: TSystemCodePage;

procedure Check(aOk: Boolean; aNumber: Integer);
begin
  AssertTrue('Row ' + IntToStr(aNumber), aOk);
end;

procedure Start(aEncoding: TEncoding = nil);
begin
  FreeAndNil(Writer);
  FreeAndNil(Reader);
  Stream.Clear;
  Writer := TBinaryWriter.Create(Stream, aEncoding);
  Reader := TBinaryReader.Create(Stream, aEncoding);
end;

procedure StartWith(const aBytes: array of Byte; aEncoding: TEncoding = nil);
begin
  Start(aEncoding);
  if Length(aBytes) > 0 then
    Stream.WriteBuffer(aBytes[0], Length(aBytes));
  Stream.Position := 0;
end;

procedure CheckBytes(const aExpected: string; aNumber: Integer);
var
  Text: string;
  I: Integer;
begin
  Text := '';
  for I := 0 to Integer(Stream.Size) - 1 do
    Text := Text + IntToHex(PByte(Stream.Memory)[I], 2);
  AssertEquals('Row ' + IntToStr(aNumber), aExpected, Text);
  Stream.Position := 0;
end;

type
  TWhat = (WhatByte, WhatInteger, WhatString, WhatChar, WhatBytes, WhatChars, WhatPeek, WhatReader, WhatWriter);

{ The class of the exception that a call raises }
function Raised(aWhat: TWhat; aCount: Integer = 0): TClass;
begin
  Result := nil;
  try
    case aWhat of
      WhatByte: Reader.ReadByte;
      WhatInteger: Reader.ReadInteger;
      WhatString: Reader.ReadString;
      WhatChar: Reader.ReadChar;
      WhatBytes: Reader.ReadBytes(aCount);
      WhatChars: Reader.ReadChars(aCount);
      WhatPeek: Reader.PeekChar;
      WhatReader: TBinaryReader.Create(TStream(nil)).Free;
      WhatWriter: TBinaryWriter.Create(TStream(nil)).Free;
    end;
  except
    on E: Exception do
      Result := E.ClassType;
  end;
end;

function TestNumbers: TTestString;

begin
  Result := '';
  Start;
  Writer.Write(Byte(5));
  Writer.Write(True);
  Writer.Write(False);
  Writer.Write(ShortInt(-2));
  Writer.Write(SmallInt(-2));
  Writer.Write(Word(65534));
  Writer.Write(LongInt(-2));
  Writer.Write(Cardinal(4294967294));
  Writer.Write(Int64(-2));
  Writer.Write(UInt64($7EDCBA9876543210));
  Writer.Write(Single(1.5));
  Writer.Write(Double(-1.5));
  CheckBytes('050100FEFEFFFEFFFEFFFFFFFEFFFFFFFEFFFFFFFFFFFFFF1032547698BADC7E0000C03F000000000000F8BF', 1);
  Check(Reader.ReadByte = 5, 2);
  Check(Reader.ReadBoolean, 3);
  Check(not Reader.ReadBoolean, 4);
  Check(Reader.ReadShortInt = -2, 5);
  Check(Reader.ReadSmallInt = -2, 6);
  Check(Reader.ReadWord = 65534, 7);
  Check(Reader.ReadInteger = -2, 8);
  Check(Reader.ReadCardinal = 4294967294, 9);
  Check(Reader.ReadInt64 = -2, 10);
  Check(Reader.ReadUInt64 = $7EDCBA9876543210, 11);
  Check(Reader.ReadSingle = 1.5, 12);
  Check(Reader.ReadDouble = -1.5, 13);
  Check(Raised(WhatByte) = EReadError, 14);
end;

function TestStrings: TTestString;
var
  Long: string;
begin
  Result := '';
  Start;
  Long := StringOfChar('a', 128);
  Writer.Write(string('Gr' + unicodestring(widechar($FC)) + Euro));
  Writer.Write('');
  CheckBytes('074772C3BCE282AC00', 20);
  Check(unicodestring(Reader.ReadString) = 'Gr' + unicodestring(widechar($FC)) + Euro, 21);
  Check(Reader.ReadString = '', 22);
  Start;
  Writer.Write(Long);
  Check(Stream.Size = 130, 23);
  Stream.Position := 0;
  Check((Reader.ReadByte = $80) and (Reader.ReadByte = 1), 24);
  Stream.Position := 0;
  Check(Reader.ReadString = Long, 25);
  Start(TEncoding.Unicode);
  Writer.Write(string('A' + Euro));
  CheckBytes('044100AC20', 26);
  Check(unicodestring(Reader.ReadString) = 'A' + Euro, 27);
  { less than the count says, a negative count, one of more than five bytes, half of one }
  StartWith([9, $47, $72]);
  Check(Raised(WhatString) = EReadError, 28);
  StartWith([$FF, $FF, $FF, $FF, $0F]);
  Check(Raised(WhatString) = EStreamError, 29);
  StartWith([$FF, $FF, $FF, $FF, $FF, $FF, 1]);
  Check(Raised(WhatString) = EStreamError, 30);
  StartWith([$81]);
  Check(Raised(WhatString) = EReadError, 31);
  StartWith([$80, $80, $80, $80, $10]);
  Check(Raised(WhatString) = EStreamError, 32);
end;

function TestCharacters: TTestString;
var
  Chars: TCharArray;
  Text: string;
begin
  Result := '';
  Start;
  Writer.Write(Char('A'));
  Writer.Write(TCharArray(nil));
  SetLength(Chars, 4);
  Chars[0] := 'a'; Chars[1] := 'b'; Chars[2] := 'c'; Chars[3] := 'd';
  Writer.Write(Chars);
  Writer.Write(Chars, 1, 2);
  CheckBytes('41616263646263', 40);
  Check(Reader.PeekChar = 65, 41);
  Check(Stream.Position = 0, 42);
  Check(Reader.Read = 65, 43);
  Check(Reader.ReadChar = 'a', 44);
  Check(Length(Reader.ReadChars(2)) = 2, 45);
  Check(Stream.Position = 4, 46);
  Check(Reader.Read(Chars, 1, 3) = 3, 47);
  SetString(Text, PChar(@Chars[0]), 4);
  Check(Text = 'adbc', 48);
  Check(Reader.PeekChar = -1, 49);
  Check(Reader.Read = -1, 50);
  Check(Length(Reader.ReadChars(3)) = 0, 51);
  Check(Raised(WhatChar) = EStreamError, 52);
  Check(Raised(WhatChars, -1) = EArgumentOutOfRangeException, 53);
{$if sizeof(char)=2}
  StartWith([$C3, $A9, $E2, $82, $AC, $F0, $9F, $98, $80, $42]);
  Check(Reader.PeekChar = $E9, 54);
  Check(Reader.Read = $E9, 55);
  Check(Reader.ReadChar = Euro[1], 56);
  Check(Raised(WhatPeek) = EEncodingError, 57);
  Check(Stream.Position = 5, 58);
  Check(Raised(WhatChars, 1) = EEncodingError, 59);
  Stream.Position := 5;
  Chars := Reader.ReadChars(3);
  SetString(Text, PChar(@Chars[0]), Length(Chars));
  Check(Text = Smile + 'B', 60);
  Start;
  Writer.Write(string(Smile));
  CheckBytes('04F09F9880', 61);
  StartWith([$3D, $D8, 0, $DE, $42], TEncoding.Unicode);
  Check((Reader.Read = $D83D) and (Reader.Read = $DE00), 62);
  Check(Raised(WhatChar) = EEncodingError, 63);
{$endif}
  { half of a character, and bytes that are none }
  StartWith([$C3]);
  Check(Raised(WhatChar) = EEncodingError, 64);
  StartWith([$C3, $41, $42, $43]);
  Check(Raised(WhatChar) = EEncodingError, 65);
end;

function TestBytes: TTestString;
var
  Data: TBytes;
begin
  Result := '';
  Start;
  SetLength(Data, 4);
  Data[0] := 1; Data[1] := 2; Data[2] := 3; Data[3] := 4;
  Writer.Write(Data);
  Writer.Write(Data, 1, 2);
  Writer.Write(TBytes(nil));
  CheckBytes('010203040203', 70);
  Check(Length(Reader.ReadBytes(4)) = 4, 71);
  Check(Reader.Read(Data, 0, 4) = 2, 72);
  Check((Data[0] = 2) and (Data[1] = 3) and (Data[2] = 3), 73);
  Check(Length(Reader.ReadBytes(4)) = 0, 74);
  Check(Raised(WhatBytes, -1) = EArgumentOutOfRangeException, 75);
  try
    Writer.Write(Data, 2, 3);
    Check(False, 76);
  except
    on EArgumentOutOfRangeException do;
  end;
  try
    Reader.Read(Data, 2, 3);
    Check(False, 77);
  except
    on EArgumentOutOfRangeException do;
  end;
  StartWith([1, 2, 3]);
  Check(Raised(WhatInteger) = EReadError, 78);
end;

function TestStreams: TTestString;
var
  Name: string;
begin
  Result := '';
  Check(Raised(WhatReader) = EArgumentNilException, 80);
  Check(Raised(WhatWriter) = EArgumentNilException, 81);
  Start;
  Writer.Write(LongInt(1));
  Check(Writer.Seek(1, soBeginning) = 1, 82);
  Writer.Write(Byte(9));
  CheckBytes('01090000', 83);
  { a stream that is not owned stays }
  Writer.Close;
  Check(Writer.BaseStream = Stream, 84);
  Check(TBinaryWriter.Null = TBinaryWriter.Null, 85);
  TBinaryWriter.Null.Close;
  TBinaryWriter.Null.Write('abc');
  Name := GetTempFileName(GetTempDir(False), 'bin');
  FreeAndNil(Writer);
  Writer := TBinaryWriter.Create(Name);
  Writer.Write('ab');
  FreeAndNil(Writer);
  Writer := TBinaryWriter.Create(Name, True);
  Writer.Write('cd');
  FreeAndNil(Writer);
  FreeAndNil(Reader);
  Reader := TBinaryReader.Create(Name);
  Check(Reader.ReadString = 'ab', 86);
  Check(Reader.ReadString = 'cd', 87);
  Check(Reader.PeekChar = -1, 88);
  FreeAndNil(Reader);
  DeleteFile(Name);
end;

function Setup: TTestString;
begin
  Result := '';
  OldCodePage := DefaultSystemCodePage;
  DefaultSystemCodePage := CP_UTF8;
  Stream := TMemoryStream.Create;
end;

function TearDown: TTestString;
begin
  Result := '';
  FreeAndNil(Writer);
  FreeAndNil(Reader);
  FreeAndNil(Stream);
  DefaultSystemCodePage := OldCodePage;
end;

procedure RegisterTests;
begin
  AddSuite('TBinaryStreamTests', @Setup, @TearDown);
  AddTest('TestNumbers', @TestNumbers, 'TBinaryStreamTests');
  AddTest('TestStrings', @TestStrings, 'TBinaryStreamTests');
  AddTest('TestCharacters', @TestCharacters, 'TBinaryStreamTests');
  AddTest('TestBytes', @TestBytes, 'TBinaryStreamTests');
  AddTest('TestStreams', @TestStreams, 'TBinaryStreamTests');
end;

end.
