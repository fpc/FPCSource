{ TStrings.LoadFromStream with an encoding, and TStringStream.ReadString and WriteString, keep every character of
  the text in a Unicode RTL (the unicodertl subtarget); TStringStream.ReadUnicodeString moves the position past
  what it read, counting bytes; the string stream's readers read nothing and keep the position where nothing is
  left to read or the position is before the start. }
program tstrencrtl;

{$mode objfpc}{$H+}

uses
{$ifdef unix}
  cwstring,
{$endif}
  SysUtils, Classes;

var
  ErrCount: Integer = 0;

procedure Check(const aName: string; aOk: Boolean);
begin
  if not aOk then
    begin
      WriteLn('FAIL ', aName);
      Inc(ErrCount);
    end;
end;

function StreamOfBytes(const aBytes: array of Byte): TMemoryStream;
begin
  Result := TMemoryStream.Create;
  if Length(aBytes) > 0 then
    Result.WriteBuffer(aBytes[0], Length(aBytes));
  Result.Position := 0;
end;

procedure CheckReadUnicodeString;
var
  lText: UnicodeString;
  lStream: TStringStream;
begin
  lText := 'abcdef';
  lStream := TStringStream.Create(lText, TEncoding.UTF8, False);
  try
    Check('read unicode first', lStream.ReadUnicodeString(3) = 'abc');
    Check('read unicode position', lStream.Position = 3);
    Check('read unicode second', lStream.ReadUnicodeString(10) = 'def');
    Check('read unicode end', lStream.Position = 6);
  finally
    lStream.Free;
  end;
end;

{ the count and the position are bytes, whatever the characters: UTF-8 41 D0 96 42 }
procedure CheckByteCount;
var
  lText, lFirst: UnicodeString;
  lStream: TStringStream;
begin
  lText := 'A' + WideChar($0416) + 'B';
  lFirst := 'A' + WideChar($0416);
  lStream := TStringStream.Create(lText, TEncoding.UTF8, False);
  try
    Check('byte count size', lStream.Size = 4);
    Check('byte count first', lStream.ReadUnicodeString(3) = lFirst);
    Check('byte count position', lStream.Position = 3);
    Check('byte count second', lStream.ReadUnicodeString(5) = 'B');
    Check('byte count end', lStream.Position = 4);
  finally
    lStream.Free;
  end;
end;

{ a string stream of one byte whose byte array is longer (it was written to) or exactly as long (it was created
  from the text) }
function OneByteStream(aGrown: Boolean): TStringStream;
var
  lText: UnicodeString;
begin
  if aGrown then
    begin
      lText := '';
      Result := TStringStream.Create(lText, TEncoding.UTF8, False);
      Result.WriteString('a');
    end
  else
    begin
      lText := 'a';
      Result := TStringStream.Create(lText, TEncoding.UTF8, False);
    end;
end;

function ReadLength(aStream: TStringStream; aReader, aCount: Integer): Integer;
begin
  case aReader of
    0: Result := Length(aStream.ReadUnicodeString(aCount));
    1: Result := Length(aStream.ReadAnsiString(aCount));
  else
    Result := Length(aStream.ReadString(aCount));
  end;
end;

procedure CheckRead(const aName: string; aGrown: Boolean; aReader: Integer; aPosition: Int64; aCount, aLength: Integer;
  aEndPosition: Int64);
var
  lStream: TStringStream;
begin
  lStream := OneByteStream(aGrown);
  try
    try
      lStream.Position := aPosition;
    except
      { a debug RTL's Seek raises after it has set a negative position }
      if aPosition >= 0 then
        raise;
    end;
    try
      Check(aName + ' length', ReadLength(lStream, aReader, aCount) = aLength);
    except
      on E: Exception do
        Check(aName + ' raised ' + E.ClassName, False);
    end;
    Check(aName + ' position', lStream.Position = aEndPosition);
  finally
    lStream.Free;
  end;
end;

procedure CheckBounds;
const
  cReader: array[0..2] of string = ('unicode', 'ansi', 'string');
  cGrown: array[Boolean] of string = ('exact', 'grown');
var
  lReader: Integer;
  lGrown: Boolean;
  lName: string;
begin
  for lReader := 0 to 2 do
    for lGrown := False to True do
      begin
        lName := 'bounds ' + cReader[lReader] + ' ' + cGrown[lGrown];
        CheckRead(lName + ' whole', lGrown, lReader, 0, 5, 1, 1);
        CheckRead(lName + ' count 0', lGrown, lReader, 0, 0, 0, 0);
        CheckRead(lName + ' count -1', lGrown, lReader, 0, -1, 0, 0);
        CheckRead(lName + ' before start', lGrown, lReader, -1, 1, 0, -1);
        CheckRead(lName + ' at end', lGrown, lReader, 1, 1, 0, 1);
        CheckRead(lName + ' past end', lGrown, lReader, 2, 1, 0, 2);
        CheckRead(lName + ' past end count 0', lGrown, lReader, 2, 0, 0, 2);
        CheckRead(lName + ' far past end', lGrown, lReader, 5, 1, 0, 5);
{$ifdef cpu64}
        { a distance past the end that does not fit a longint }
        CheckRead(lName + ' 2^31 past end', lGrown, lReader, 2147483650, 1, 0, 2147483650);
{$endif cpu64}
      end;
end;

procedure CheckLoad(const aName: string; const aText: UnicodeString; aSaveEncoding, aLoadEncoding: TEncoding;
  aBOM: Boolean);
var
  lList: TStringList;
  lStream: TMemoryStream;
begin
  lStream := TMemoryStream.Create;
  lList := TStringList.Create;
  try
    lList.WriteBOM := aBOM;
    lList.Add(aText);
    lList.SaveToStream(lStream, aSaveEncoding);
    lList.Clear;
    lStream.Position := 0;
    if Assigned(aLoadEncoding) then
      lList.LoadFromStream(lStream, aLoadEncoding)
    else
      lList.LoadFromStream(lStream);
    Check(aName + ' count', lList.Count = 1);
    Check(aName + ' text', (lList.Count = 1) and (lList[0] = aText));
  finally
    lList.Free;
    lStream.Free;
  end;
end;

{ loads bytes given here, not written by SaveToStream }
procedure CheckLoadBytes(const aName: string; const aBytes: array of Byte; aEncoding: TEncoding; aCount: Integer;
  const aFirst: UnicodeString);
var
  lList: TStringList;
  lStream: TMemoryStream;
begin
  lStream := StreamOfBytes(aBytes);
  lList := TStringList.Create;
  try
    if Assigned(aEncoding) then
      lList.LoadFromStream(lStream, aEncoding)
    else
      lList.LoadFromStream(lStream);
    Check(aName + ' count', lList.Count = aCount);
    if aCount > 0 then
      Check(aName + ' text', (lList.Count > 0) and (lList[0] = aFirst));
  finally
    lList.Free;
    lStream.Free;
  end;
end;

type
  TCountedEncoding = class(TMBCSEncoding)
  public
    destructor Destroy; override;
    function Clone: TEncoding; override;
  end;

var
  Destroyed: Integer = 0;

destructor TCountedEncoding.Destroy;
begin
  Inc(Destroyed);
  inherited Destroy;
end;

function TCountedEncoding.Clone: TEncoding;
begin
  Result := TCountedEncoding.Create(CodePage, 0, 0);
end;

{ a list can be given its own encoding: to load a text like the one before }
procedure CheckOwnEncoding;
var
  lList: TStringList;
  lStream: TMemoryStream;
  lEncoding: TEncoding;
begin
  lStream := StreamOfBytes([Ord('a')]);
  lEncoding := TCountedEncoding.Create(28591, 0, 0);
  lList := TStringList.Create;
  try
    lList.LoadFromStream(lStream, lEncoding);
    lStream.Position := 0;
    Destroyed := 0;
    lList.LoadFromStream(lStream, lList.Encoding);
    Check('own encoding', Destroyed = 0);
    lList.DefaultEncoding := lEncoding;
    lList.DefaultEncoding := lList.DefaultEncoding;
    Check('own default encoding', Destroyed = 0);
  finally
    lList.Free;
    lEncoding.Free;
    lStream.Free;
  end;
end;

procedure CheckStringStream(const aName: string; const aText: UnicodeString; aBytes: Integer);
var
  lEmpty: UnicodeString;
  lStream: TStringStream;
begin
  lEmpty := '';
  lStream := TStringStream.Create(lEmpty, TEncoding.UTF8, False);
  try
    lStream.WriteString(aText);
    Check(aName + ' size', lStream.Size = aBytes);
    Check(aName + ' data string', lStream.DataString = aText);
    lStream.Position := 0;
    Check(aName + ' read', lStream.ReadString(lStream.Size) = aText);
    Check(aName + ' read position', lStream.Position = aBytes);
  finally
    lStream.Free;
  end;
end;

{$if sizeof(char)=2}
{ reads bytes given here, not written by WriteString }
procedure CheckStreamBytes(const aName: string; const aBytes: array of Byte; const aText: UnicodeString);
var
  lEmpty: UnicodeString;
  lStream: TStringStream;
begin
  lEmpty := '';
  lStream := TStringStream.Create(lEmpty, TEncoding.UTF8, False);
  try
    lStream.WriteBuffer(aBytes[0], Length(aBytes));
    lStream.Position := 0;
    Check(aName + ' read', lStream.ReadString(lStream.Size) = aText);
    Check(aName + ' read position', lStream.Position = Length(aBytes));
  finally
    lStream.Free;
  end;
end;

var
  Wide: UnicodeString;
{$endif}

begin
  CheckReadUnicodeString;
  CheckByteCount;
  CheckBounds;
  CheckOwnEncoding;
  CheckLoad('ascii utf8', 'plain text', TEncoding.UTF8, TEncoding.UTF8, False);
  CheckLoad('ascii bom', 'plain text', TEncoding.UTF8, nil, True);
  CheckLoadBytes('empty', [], TEncoding.UTF8, 0, '');
  CheckLoadBytes('utf8 bom only', [$EF, $BB, $BF], nil, 0, '');
  CheckStringStream('ascii stream', 'plain text', 10);
{$if sizeof(char)=2}
  { a single byte system code page, whatever the runner's, so that a detour through an AnsiString loses text }
  DefaultSystemCodePage := 1252;
  { U+0416, U+1F600 and U+00E9: no single byte code page holds all three }
  Wide := 'A' + WideChar($0416) + WideChar($D83D) + WideChar($DE00) + WideChar($00E9);
  CheckLoad('utf8', Wide, TEncoding.UTF8, TEncoding.UTF8, False);
  CheckLoad('utf16', Wide, TEncoding.Unicode, TEncoding.Unicode, False);
  CheckLoad('utf16 big endian', Wide, TEncoding.BigEndianUnicode, TEncoding.BigEndianUnicode, False);
  CheckLoad('utf8 bom', Wide, TEncoding.UTF8, nil, True);
  CheckLoad('utf16 bom', Wide, TEncoding.Unicode, nil, True);
  CheckLoadBytes('utf8 bytes', [$41, $D0, $96, $F0, $9F, $98, $80, $C3, $A9], TEncoding.UTF8, 1, Wide);
{$ifdef ENDIAN_LITTLE}
  { TEncoding.Unicode reads native-endian units }
  CheckLoadBytes('utf16 bom bytes', [$FF, $FE, $41, $00, $16, $04, $3D, $D8, $00, $DE, $E9, $00], nil, 1, Wide);
{$endif}
  CheckStringStream('stream', Wide, 1 + 2 + 4 + 2);
  CheckStreamBytes('stream bytes', [$41, $D0, $96, $F0, $9F, $98, $80, $C3, $A9], Wide);
{$endif}
  if ErrCount <> 0 then
    Halt(1);
  WriteLn('ok');
end.
