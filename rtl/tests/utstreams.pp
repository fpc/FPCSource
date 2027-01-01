unit utstreams;

{$mode objfpc}{$H+}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, System.Types, System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, Types, punit, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

// Write 100 bytes at 10 bytes below High(PtrInt) to aStream
procedure CheckOverflow(aStream: TMemoryStream);

var
  lBuf: array[0..99] of Byte;
  lRaised: Boolean;

begin
  FillChar(lBuf, SizeOf(lBuf), 1);
  aStream.Position:=High(PtrInt)-10;
  lRaised:=False;
  try
    aStream.Write(lBuf, SizeOf(lBuf));
  except
    on EStreamError do
      lRaised:=True;
  end;
  AssertTrue(aStream.ClassName+': write past High(PtrInt) raises EStreamError',lRaised);
  AssertEquals(aStream.ClassName+': size after a failed write',Int64(0),aStream.Size);
end;


// Write 100 bytes at aStream's start
procedure CheckNormalWrite(aStream: TMemoryStream);

var
  lBuf: array[0..99] of Byte;

begin
  FillChar(lBuf, SizeOf(lBuf), 2);
  aStream.Position:=0;
  AssertEquals(aStream.ClassName+': result of a write after a failed one',Longint(SizeOf(lBuf)),aStream.Write(lBuf,SizeOf(lBuf)));
  AssertEquals(aStream.ClassName+': size after a write after a failed one',Int64(SizeOf(lBuf)),aStream.Size);
end;


// Checks writes to aStream and frees it
procedure CheckMemoryStream(aStream: TMemoryStream);

begin
  try
    CheckOverflow(aStream);
    CheckNormalWrite(aStream);
  finally
    aStream.Free;
  end;
end;


procedure TestMemoryOverflow;

begin
  CheckMemoryStream(TMemoryStream.Create);
  CheckMemoryStream(TBytesStream.Create);
  CheckMemoryStream(TStringStream.Create(''));
end;


type
  // a descendant that redeclares no SetSize, resizing itself from its own methods
  TPlainMemoryStream = class(TMemoryStream)
  public
    procedure ResizeByConstant;
    procedure ResizeByLongint(aSize: Longint);
    procedure ResizeByInt64(aSize: Int64);
  end;

  // the same, below TBytesStream and TStringStream
  TPlainBytesStream = class(TBytesStream)
  public
    procedure ResizeByLongint(aSize: Longint);
  end;

  TPlainStringStream = class(TStringStream)
  public
    procedure ResizeByLongint(aSize: Longint);
  end;

procedure TPlainMemoryStream.ResizeByConstant;

begin
  SetSize(5);
end;


procedure TPlainMemoryStream.ResizeByLongint(aSize: Longint);

begin
  SetSize(aSize);
end;


procedure TPlainMemoryStream.ResizeByInt64(aSize: Int64);

begin
  SetSize(aSize);
end;


procedure TPlainBytesStream.ResizeByLongint(aSize: Longint);

begin
  SetSize(aSize);
end;


procedure TPlainStringStream.ResizeByLongint(aSize: Longint);

begin
  SetSize(aSize);
end;


procedure TestSetSize;

var
  lPlain: TPlainMemoryStream;
  lBytes: TPlainBytesStream;
  lString: TPlainStringStream;
  lMemory: TMemoryStream;
  lWord: Longword;
  lInt64: Int64;
begin
  lPlain:=TPlainMemoryStream.Create;
  try
    lPlain.ResizeByConstant;
    AssertEquals('SetSize(5) inside a descendant',Int64(5),lPlain.Size);
    lPlain.ResizeByLongint(9);
    AssertEquals('SetSize(Longint) inside a descendant',Int64(9),lPlain.Size);
    lPlain.ResizeByInt64(12);
    AssertEquals('SetSize(Int64) inside a descendant',Int64(12),lPlain.Size);
    lPlain.ResizeByLongint(0);
    AssertEquals('SetSize(Longint 0) inside a descendant',Int64(0),lPlain.Size);
  finally
    lPlain.Free;
  end;
  lBytes:=TPlainBytesStream.Create;
  try
    lBytes.ResizeByLongint(7);
    AssertEquals('SetSize(Longint) inside a TBytesStream descendant',Int64(7),lBytes.Size);
  finally
    lBytes.Free;
  end;
  lString:=TPlainStringStream.Create('');
  try
    lString.ResizeByLongint(6);
    AssertEquals('SetSize(Longint) inside a TStringStream descendant',Int64(6),lString.Size);
  finally
    lString.Free;
  end;

  lMemory:=TMemoryStream.Create;
  try
    lMemory.SetSize(3);
    AssertEquals('SetSize(3)',Int64(3),lMemory.Size);
    lWord:=4;
    lMemory.SetSize(lWord*lWord);
    AssertEquals('SetSize(Longword)',Int64(16),lMemory.Size);
    lInt64:=20;
    lMemory.SetSize(lInt64);
    AssertEquals('SetSize(Int64)',Int64(20),lMemory.Size);
    lMemory.Size:=8;
    AssertEquals('Size:=8',Int64(8),lMemory.Size);
    TStream(lMemory).Size:=11;
    AssertEquals('Size:=11 through TStream',Int64(11),lMemory.Size);
  finally
    lMemory.Free;
  end;
end;


{$IF NOT DEFINED(CPUI8086) and NOT DEFINED(CPUAVR) and NOT DEFINED(CPUZ80)}
{$DEFINE TEST_SHORTREAD}
type
  // answers at most Limit bytes for each Read, and -1 from the position FailAt on
  TShortStream = class(TMemoryStream)
    Limit: LongInt;
    FailAt: Int64;
    function Read(var Buffer; Count: LongInt): LongInt; override;
  end;

function TShortStream.Read(var Buffer; Count: LongInt): LongInt;

begin
  if Position >= FailAt then
    exit(-1);
  if Count > Limit then
    Count := Limit;
  Result := inherited Read(Buffer, Count);
end;


// lines of 9 characters
function MakeSource(aSize, aLimit: LongInt; aFailAt: Int64 = MaxLongint): TShortStream;

var
  i: LongInt;
begin
  Result := TShortStream.Create;
  Result.SetSize(aSize);
  for i := 0 to aSize - 1 do
    if i mod 10 = 9 then
      PByte(Result.Memory)[i] := 10
    else
      PByte(Result.Memory)[i] := 65 + i mod 26;
  Result.Limit := aLimit;
  Result.FailAt := aFailAt;
end;


// Checks CopyFrom with a source of aSize bytes that returns at most aLimit bytes for each Read
procedure CheckCopy(aSize, aLimit: LongInt);

var
  lSource: TShortStream;
  lDest: TMemoryStream;
  lCopied: Int64;
begin
  lSource := MakeSource(aSize, aLimit);
  lDest := TMemoryStream.Create;
  // the whole source is copied, from wherever it stands
  lSource.Position := aSize div 2;
  lCopied := lDest.CopyFrom(lSource, 0);
  if (lCopied <> aSize) or (lDest.Size <> aSize) or
     ((aSize > 0) and (CompareByte(lSource.Memory^, lDest.Memory^, aSize) <> 0)) then
    FailExit(Format('CopyFrom, %d bytes, %d at a time: result %d, %d written', [aSize, aLimit, lCopied, lDest.Size]));
  lDest.Free;
  lSource.Free;
end;


// Checks LoadFromStream with a source of aSize bytes that returns at most aLimit bytes for each Read
procedure CheckLoad(aSize, aLimit: LongInt);

var
  lSource: TShortStream;
  lList: TStringList;
  lKind, lLength, i: LongInt;
  lName: string;
begin
  for lKind := 0 to 2 do
  begin
    lSource := MakeSource(aSize, aLimit);
    lList := TStringList.Create;
    lName := '';
    case lKind of
      0: begin
        lName := 'the default encoding';
        lList.LoadFromStream(lSource);
      end;
      1: begin
        lName := 'encoding ignored';
        lList.LoadFromStream(lSource, True);
      end;
      2: begin
        lName := 'UTF-8';
        lList.LoadFromStream(lSource, TEncoding.UTF8);
      end;
    end;
    lLength := 0;
    for i := 0 to lList.Count - 1 do
      Inc(lLength, Length(lList[i]));
    if (lList.Count <> (aSize + 9) div 10) or (lLength <> aSize - aSize div 10) or
       ((aSize >= 10) and (lList[aSize div 10 - 1][9] <> Chr(65 + (aSize div 10 * 10 - 2) mod 26))) then
      FailExit(Format('LoadFromStream, %s, %d bytes, %d at a time: %d lines, %d characters', [lName, aSize, aLimit, lList.Count, lLength]));
    lList.Free;
    lSource.Free;
  end;
end;


// Checks CopyFrom and LoadFromStream with a source that fails from position aFailAt on
procedure CheckFail(aSize, aLimit: LongInt; aFailAt: Int64);

var
  lSource: TShortStream;
  lDest: TMemoryStream;
  lList: TStringList;
  lKind: LongInt;
  lResult: string;
begin
  for lKind := 0 to 2 do
  begin
    lSource := MakeSource(aSize, aLimit, aFailAt);
    lDest := TMemoryStream.Create;
    lList := TStringList.Create;
    lList.Add('kept');
    lResult := 'no exception';
    try
      case lKind of
        0: lDest.CopyFrom(lSource, 0);
        1: lList.LoadFromStream(lSource);
        2: lList.LoadFromStream(lSource, True);
      end;
    except
      on E: Exception do
        lResult := E.ClassName;
    end;
    if (lResult <> 'EReadError') or (lList.Count <> 1) then
      FailExit(Format('a Read that fails after %d bytes, %d: %s, %d lines', [aFailAt, lKind, lResult, lList.Count]));
    lList.Free;
    lDest.Free;
    lSource.Free;
  end;
end;


procedure TestShortRead;

const
  // of CopyFrom
  BlockSize = $20000;
  // the first buffer of LoadFromStream
  LoadSize = 1024;

begin
  CheckCopy(0, 100);
  CheckCopy(1000, 1);
  CheckCopy(1000, 999);
  CheckCopy(1000, MaxLongint);
  CheckCopy(BlockSize, BlockSize);
  CheckCopy(BlockSize + 1000, 4096);
  CheckCopy(BlockSize + 1000, BlockSize);
  CheckCopy(3 * BlockSize, BlockSize);

  CheckLoad(0, 100);
  CheckLoad(1000, 1);
  CheckLoad(1000, 999);
  CheckLoad(1000, MaxLongint);
  CheckLoad(LoadSize, LoadSize);
  CheckLoad(LoadSize, LoadSize div 2);
  CheckLoad(LoadSize + 1, LoadSize);
  // ends with the second buffer
  CheckLoad(3 * LoadSize, 1000);
  CheckLoad(100000, 1000);
  CheckLoad(100000, MaxLongint);

  CheckFail(1000, 300, 0);
  CheckFail(1000, 300, 600);
  AssertPassed('Streams that return less than asked');
end;
{$ENDIF}


// Returns a stream with the given bytes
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
    AssertTrue('read unicode first', lStream.ReadUnicodeString(3) = 'abc');
    AssertTrue('read unicode position', lStream.Position = 3);
    AssertTrue('read unicode second', lStream.ReadUnicodeString(10) = 'def');
    AssertTrue('read unicode end', lStream.Position = 6);
  finally
    lStream.Free;
  end;
end;


// the count and the position are bytes, whatever the characters: UTF-8 41 D0 96 42
procedure CheckByteCount;

var
  lText, lFirst: UnicodeString;
  lStream: TStringStream;
begin
  lText := 'A' + WideChar($0416) + 'B';
  lFirst := 'A' + WideChar($0416);
  lStream := TStringStream.Create(lText, TEncoding.UTF8, False);
  try
    AssertTrue('byte count size', lStream.Size = 4);
    AssertTrue('byte count first', lStream.ReadUnicodeString(3) = lFirst);
    AssertTrue('byte count position', lStream.Position = 3);
    AssertTrue('byte count second', lStream.ReadUnicodeString(5) = 'B');
    AssertTrue('byte count end', lStream.Position = 4);
  finally
    lStream.Free;
  end;
end;


// Returns a string stream of one byte, written to when aGrown is True, else created from the text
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


// Returns the number of characters read by the reader method with number aReader
function ReadLength(aStream: TStringStream; aReader, aCount: Integer): Integer;

begin
  case aReader of
    0: Result := Length(aStream.ReadUnicodeString(aCount));
    1: Result := Length(aStream.ReadAnsiString(aCount));
  else
    Result := Length(aStream.ReadString(aCount));
  end;
end;


// Checks the length and the end position of a read in a stream of one byte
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
      // a debug RTL's Seek raises after it has set a negative position
      if aPosition >= 0 then
        raise;
    end;
    try
      AssertTrue(aName + ' length', ReadLength(lStream, aReader, aCount) = aLength);
    except
      on E: EFail do
        raise;
      on E: Exception do
        FailExit(aName + ' raised ' + E.ClassName);
    end;
    AssertTrue(aName + ' position', lStream.Position = aEndPosition);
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
        // a distance past the end that does not fit a longint
        CheckRead(lName + ' 2^31 past end', lGrown, lReader, 2147483650, 1, 0, 2147483650);
{$endif cpu64}
      end;
end;


// Checks that aText is the same after saving and loading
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
    AssertTrue(aName + ' count', lList.Count = 1);
    AssertTrue(aName + ' text', (lList.Count = 1) and (lList[0] = aText));
  finally
    lList.Free;
    lStream.Free;
  end;
end;


// loads bytes given here, not written by SaveToStream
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
    AssertTrue(aName + ' count', lList.Count = aCount);
    if aCount > 0 then
      AssertTrue(aName + ' text', (lList.Count > 0) and (lList[0] = aFirst));
  finally
    lList.Free;
    lStream.Free;
  end;
end;


// Checks that a string stream returns the text that was written
procedure CheckStringStream(const aName: string; const aText: UnicodeString; aBytes: Integer);

var
  lEmpty: UnicodeString;
  lStream: TStringStream;
begin
  lEmpty := '';
  lStream := TStringStream.Create(lEmpty, TEncoding.UTF8, False);
  try
    lStream.WriteString(aText);
    AssertTrue(aName + ' size', lStream.Size = aBytes);
    AssertTrue(aName + ' data string', lStream.DataString = aText);
    lStream.Position := 0;
    AssertTrue(aName + ' read', lStream.ReadString(lStream.Size) = aText);
    AssertTrue(aName + ' read position', lStream.Position = aBytes);
  finally
    lStream.Free;
  end;
end;


{$if sizeof(char)=2}
// reads bytes given here, not written by WriteString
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
    AssertTrue(aName + ' read', lStream.ReadString(lStream.Size) = aText);
    AssertTrue(aName + ' read position', lStream.Position = Length(aBytes));
  finally
    lStream.Free;
  end;
end;
{$endif}


type
  // Encoding that counts the destroyed instances
  TCountedEncoding = class(TMBCSEncoding)
  public
    destructor Destroy; override;
    // Returns a new instance with the same code page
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
  Result:=TCountedEncoding.Create(CodePage,0,0);
end;


// Checks that a list keeps its encoding when it is set to its own encoding
procedure CheckOwnEncoding;

var
  lList: TStringList;
  lStream: TMemoryStream;
  lEncoding: TEncoding;

begin
  lStream:=StreamOfBytes([Ord('a')]);
  lEncoding:=TCountedEncoding.Create(28591,0,0);
  lList:=TStringList.Create;
  try
    lList.LoadFromStream(lStream,lEncoding);
    lStream.Position:=0;
    Destroyed:=0;
    lList.LoadFromStream(lStream,lList.Encoding);
    AssertEquals('Load with the encoding of the list: destroyed encodings',0,Destroyed);
    lList.DefaultEncoding:=lEncoding;
    lList.DefaultEncoding:=lList.DefaultEncoding;
    AssertEquals('Set DefaultEncoding to itself: destroyed encodings',0,Destroyed);
  finally
    lList.Free;
    lEncoding.Free;
    lStream.Free;
  end;
end;


procedure TestStringEncodings;

{$if sizeof(char)=2}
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
  DefaultSystemCodePage := 1252;
  // U+0416, U+1F600 and U+00E9: no single byte code page holds all three
  Wide := 'A' + WideChar($0416) + WideChar($D83D) + WideChar($DE00) + WideChar($00E9);
  CheckLoad('utf8', Wide, TEncoding.UTF8, TEncoding.UTF8, False);
  CheckLoad('utf16', Wide, TEncoding.Unicode, TEncoding.Unicode, False);
  CheckLoad('utf16 big endian', Wide, TEncoding.BigEndianUnicode, TEncoding.BigEndianUnicode, False);
  CheckLoad('utf8 bom', Wide, TEncoding.UTF8, nil, True);
  CheckLoad('utf16 bom', Wide, TEncoding.Unicode, nil, True);
  CheckLoadBytes('utf8 bytes', [$41, $D0, $96, $F0, $9F, $98, $80, $C3, $A9], TEncoding.UTF8, 1, Wide);
{$ifdef ENDIAN_LITTLE}
  // TEncoding.Unicode reads native-endian units
  CheckLoadBytes('utf16 bom bytes', [$FF, $FE, $41, $00, $16, $04, $3D, $D8, $00, $DE, $E9, $00], nil, 1, Wide);
{$endif}
  CheckStringStream('stream', Wide, 1 + 2 + 4 + 2);
  CheckStreamBytes('stream bytes', [$41, $D0, $96, $F0, $9F, $98, $80, $C3, $A9], Wide);
{$endif}
end;


type
  TStrHolder = class(TComponent)
  private
    FText: string;
    FUText: UnicodeString;
  published
    // Ansi string property
    property Text: string read FText write FText;
    // Unicode string property
    property UText: UnicodeString read FUText write FUText;
  end;


// Return the component aSrc after a binary to text to binary round trip
function RoundTrip(aSrc: TStrHolder; aEncoding: TObjectTextEncoding): TStrHolder;

var
  lBin, lText, lBin2: TMemoryStream;

begin
  lBin:=TMemoryStream.Create;
  lText:=TMemoryStream.Create;
  lBin2:=TMemoryStream.Create;
  try
    lBin.WriteComponent(aSrc);
    lBin.Position:=0;
    ObjectBinaryToText(lBin,lText,aEncoding);
    lText.Position:=0;
    ObjectTextToBinary(lText,lBin2);
    lBin2.Position:=0;
    Result:=TStrHolder.Create(nil);
    lBin2.ReadComponent(Result);
  finally
    lBin.Free;
    lText.Free;
    lBin2.Free;
  end;
end;


// Round trip aValue through aEncoding with aCodePage as default system code page
procedure CheckValue(aCodePage: TSystemCodePage; aEncoding: TObjectTextEncoding; const aValue: UnicodeString; const aMsg: string);

var
  lSrc, lDst: TStrHolder;
  lAnsi: string;

begin
  DefaultSystemCodePage:=aCodePage;
  lSrc:=TStrHolder.Create(nil);
  try
    lAnsi:=string(aValue);
    lSrc.Text:=lAnsi;
    lSrc.UText:=aValue;
    lDst:=RoundTrip(lSrc,aEncoding);
    try
      AssertTrue(aMsg+' ansi property',lDst.Text=lAnsi);
      AssertTrue(aMsg+' unicode property',lDst.UText=aValue);
    finally
      lDst.Free;
    end;
  finally
    lSrc.Free;
  end;
end;


// Return the text of aText converted to binary and back
function TextRoundTrip(const aText: string): string;

var
  lText, lBin, lText2: TStringStream;

begin
  lText:=TStringStream.Create(aText);
  lBin:=TStringStream.Create('');
  lText2:=TStringStream.Create('');
  try
    ObjectTextToBinary(lText,lBin);
    lBin.Position:=0;
    ObjectBinaryToText(lBin,lText2);
    Result:=lText2.DataString;
  finally
    lText.Free;
    lBin.Free;
    lText2.Free;
  end;
end;


// Check a unit qualified class name of more than 255 characters
procedure CheckLongClassName;

var
  lUnitName, lResult: string;

begin
  lUnitName:='U'+StringOfChar('x',300);
  lResult:=TextRoundTrip('object Obj1: '+lUnitName+'/TStrHolder'+LineEnding+'end'+LineEnding);
  AssertTrue('long unit qualified class name',Pos(lUnitName+'/TStrHolder',lResult)>0);
end;


procedure TestObjectText;

const
  cLatin: UnicodeString = 'Gr'#$00FC#$00DF'e '#$00E9't'#$00E9;
  cMixed: UnicodeString = 'Gr'#$00FC#$00DF'e '#$0416#$03A9' '#$20AC' it''s';

var
  lLong: UnicodeString;

begin
  lLong:=StringOfChar(WideChar('a'),300)+cMixed;
  CheckValue(CP_UTF8,oteDFM,'plain ascii','ascii, utf-8, dfm');
  CheckValue(CP_UTF8,oteDFM,cMixed,'non-ascii, utf-8, dfm');
  CheckValue(CP_UTF8,oteDFM,lLong,'long non-ascii, utf-8, dfm');
  CheckValue(CP_UTF8,oteLFM,cMixed,'non-ascii, utf-8, lfm');
  CheckValue(CP_UTF8,oteLFM,lLong,'long non-ascii, utf-8, lfm');
  CheckValue(1252,oteDFM,cLatin,'latin, cp1252, dfm');
  CheckValue(1252,oteDFM,StringOfChar(WideChar('b'),300)+cLatin,'long latin, cp1252, dfm');
  CheckLongClassName;
end;


procedure TestOpenMissingFile;

begin
  ExpectException('tw0803: TFileStream of a file that does not exist',EFOpenError);
  TFileStream.Create('a nonexistent file',fmOpenRead).Free;
end;


procedure TestNegativePosition;

var
  lStream: TStream;
  lValue: Longint;

begin
  lValue:=1;
  lStream:=TMemoryStream.Create;
  try
    try
      lStream.Position:=-1;
    except
      on E: EStreamError do;
    end;
    AssertEquals('tw13318: Write at a negative position',Longint(0),lStream.Write(lValue,SizeOf(lValue)));
  finally
    lStream.Free;
  end;
end;


procedure TestStreamAdapter;

var
  lStream: TMemoryStream;
  lSource,lDest: IStream;
  lRead,lWritten,lPosition: LargeUInt;
  lCount: DWord;
  lBuffer: array[0..3] of AnsiChar;

begin
  lBuffer:='test';
  lStream:=TMemoryStream.Create;
  try
    lStream.Write(lBuffer,4);
    lStream.Position:=0;
    FillChar(lBuffer,SizeOf(lBuffer),0);
    lSource:=TStreamAdapter.Create(lStream,soReference);
    lDest:=TStreamAdapter.Create(TMemoryStream.Create,soOwned);
    lSource.SetSize(3);
    lSource.CopyTo(lDest,4,lRead,lWritten);
    AssertTrue('tw16161: CopyTo reads up to the end',lRead=3);
    AssertTrue('tw16161: CopyTo writes what it read',lWritten=3);
    lDest.Seek(0,STREAM_SEEK_SET,lPosition);
    lDest.Read(@lBuffer[0],lRead,@lCount);
    AssertTrue('tw16161: Number of bytes in the copy',lCount=3);
    AssertTrue('tw16161: Copied bytes',(lBuffer[0]='t') and (lBuffer[1]='e') and (lBuffer[2]='s'));
  finally
    lSource:=nil;
    lDest:=nil;
    lStream.Free;
  end;
end;


type
  TBinaryReader = class(TBinaryObjectReader)
  end;

// Returns a reader for the start of aStream
function CreateReader(aStream: TStream): TBinaryReader;

begin
  aStream.Position:=0;
  Result:=TBinaryReader.Create(aStream,100);
end;


procedure TestReadDate;

const
  cDate: TDateTime = 41488.5270635417;

var
  lStream: TMemoryStream;
  lWriter: TBinaryObjectWriter;
  lReader: TBinaryReader;
  lDate: TDateTime;
  lValue: QWord;

begin
  lStream:=TMemoryStream.Create;
  try
    lWriter:=TBinaryObjectWriter.Create(lStream,100);
    try
      lWriter.WriteDate(cDate);
    finally
      lWriter.Free;
    end;
    lReader:=CreateReader(lStream);
    try
      AssertTrue('tw25170: Type of a date',lReader.ReadValue=vaDate);
      AssertTrue('tw25170: ReadDate returns the written date',lReader.ReadDate=cDate);
    finally
      lReader.Free;
    end;
    lReader:=CreateReader(lStream);
    try
      lReader.ReadValue;
      lValue:=lReader.ReadQWord;
      Move(lValue,lDate,SizeOf(lDate));
      AssertTrue('tw25170: ReadQWord returns the bytes of the date',lDate=cDate);
    finally
      lReader.Free;
    end;
  finally
    lStream.Free;
  end;
end;


type
  // Component with a wide string property, its name is in the stream of TestUTF8Property
  TTestClass = class(TComponent)
  private
    FWStr: WideString;
    FRealProp: Real;
  published
    // Wide string property
    property Wstr: WideString read FWStr write FWStr;
    // Real property
    property RealProp: Real read FRealProp write FRealProp;
  end;

// Checks that the properties survive a binary and a text stream
procedure CheckProperties(const aMessage: String; const aValue: WideString; aReal: Real);

var
  lSource,lDest: TTestClass;
  lBinary,lText,lBinary2: TMemoryStream;

begin
  lSource:=TTestClass.Create(nil);
  lDest:=TTestClass.Create(nil);
  lBinary:=TMemoryStream.Create;
  lText:=TMemoryStream.Create;
  lBinary2:=TMemoryStream.Create;
  try
    lSource.Wstr:=aValue;
    lSource.RealProp:=aReal;
    lBinary.WriteComponent(lSource);
    lBinary.Position:=0;
    lBinary.ReadComponent(lDest);
    AssertTrue(aMessage+': wide string from binary',lDest.Wstr=aValue);
    AssertTrue(aMessage+': real from binary',lDest.RealProp=aReal);
    lDest.Wstr:='';
    lDest.RealProp:=0;
    lBinary.Position:=0;
    ObjectBinaryToText(lBinary,lText);
    lText.Position:=0;
    ObjectTextToBinary(lText,lBinary2);
    lBinary2.Position:=0;
    lBinary2.ReadComponent(lDest);
    AssertTrue(aMessage+': wide string from text',lDest.Wstr=aValue);
    AssertTrue(aMessage+': real from text',lDest.RealProp=aReal);
  finally
    lBinary2.Free;
    lText.Free;
    lBinary.Free;
    lDest.Free;
    lSource.Free;
  end;
end;


const
  cMixedText: WideString = #$43f#$440#$438#$432#$435#$442', '#$43f#$440#$44B#$432#$456#$442#$430#$43d#$44c#$43d#$435' - pr'#$fc'fung spa'#$df' gut';

procedure TestWideProperty;

begin
  CheckProperties('tw3595',WideString(WideChar(255))+WideChar(256)+WideChar(257)+#0#1'abcde'#127+WideChar(128)+WideChar(129),0);
  CheckProperties('tw3758',WideString(WideChar($1f00))+WideChar($203),0);
  CheckProperties('tw13015',cMixedText,0);
  CheckProperties('tw10791: large value','',1e10);
  CheckProperties('tw10791: integer value','',1);
end;


procedure TestUTF8Property;

const
  cData: array[0..84] of AnsiChar=(
    'T','P','F','0',#010,'T','T','e','s','t','C','l','a','s','s',
    #000,#004,'W','s','t','r',#020,'9',#000,#000,#000,#208,#191,#209,#128,
    #208,#184,#208,#178,#208,#181,#209,#130,',',' ',#208,#191,#209,#128,#209,
    #139,#208,#178,#209,#150,#209,#130,#208,#176,#208,#189,#209,#140,#208,#189,
    #208,#181,' ','-',' ','p','r',#195,#188,'f','u','n','g',' ','s',
    'p','a',#195,#159,' ','g','u','t',#000,#000);

var
  lStream: TMemoryStream;
  lComponent: TComponent;

begin
  lComponent:=nil;
  RegisterClass(TTestClass);
  lStream:=TMemoryStream.Create;
  try
    lStream.WriteBuffer(cData,SizeOf(cData));
    lStream.Position:=0;
    lComponent:=lStream.ReadComponent(nil);
    AssertTrue('tw13015: Class of the component',lComponent is TTestClass);
    AssertTrue('tw13015: Wide string property from UTF-8',TTestClass(lComponent).Wstr=cMixedText);
  finally
    lComponent.Free;
    lStream.Free;
    UnRegisterClass(TTestClass);
  end;
end;


type
  // Writes an empty string in DefineProperties
  TDefineComponent = class(TComponent)
  private
    FValue: string;
    procedure ReadValue(aReader: TReader);
    procedure WriteValue(aWriter: TWriter);
  protected
    procedure DefineProperties(aFiler: TFiler); override;
  end;

procedure TDefineComponent.ReadValue(aReader: TReader);

begin
  FValue:=aReader.ReadString;
end;


procedure TDefineComponent.WriteValue(aWriter: TWriter);

begin
  aWriter.WriteString(FValue);
end;


procedure TDefineComponent.DefineProperties(aFiler: TFiler);

begin
  aFiler.DefineProperty('stringvar',@ReadValue,@WriteValue,True);
end;


procedure TestDefineEmptyString;

var
  lComponent: TDefineComponent;
  lBinary: TMemoryStream;
  lText: TBytesStream;
  lResult: RawByteString;

begin
  lComponent:=TDefineComponent.Create(nil);
  lBinary:=TMemoryStream.Create;
  lText:=TBytesStream.Create;
  try
    lBinary.WriteComponent(lComponent);
    lBinary.Position:=0;
    ObjectBinaryToText(lBinary,lText);
    lResult:='';
    SetString(lResult,PAnsiChar(lText.Memory),lText.Size);
    AssertTrue('tw4519: Empty string in the text',Pos(RawByteString('stringvar = '''''),lResult)>0);
  finally
    lText.Free;
    lBinary.Free;
    lComponent.Free;
  end;
end;


type
  TEventComponent = class(TComponent)
  public
    procedure DoChange(aSender: TObject);
  end;

  // Has events that are handled by components it does not stream
  TEventOwner = class(TComponent)
  private
    FFirst,FSecond: TEventComponent;
    FOnFirst,FOnSecond: TNotifyEvent;
  public
    constructor Create(aOwner: TComponent); override;
    procedure GetChildren(aProc: TGetChildProc; aRoot: TComponent); override;
  published
    // Handled by the first component
    property OnFirst: TNotifyEvent read FOnFirst write FOnFirst;
    // Handled by the second component
    property OnSecond: TNotifyEvent read FOnSecond write FOnSecond;
  end;

procedure TEventComponent.DoChange(aSender: TObject);

begin
  Tag:=Tag+1;
end;


constructor TEventOwner.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  FFirst:=TEventComponent.Create(Self);
  FOnFirst:=@FFirst.DoChange;
  FSecond:=TEventComponent.Create(Self);
  FOnSecond:=@FSecond.DoChange;
end;


procedure TEventOwner.GetChildren(aProc: TGetChildProc; aRoot: TComponent);

begin
end;


procedure TestEventProperties;

var
  lOwner: TEventOwner;
  lStream: TMemoryStream;

begin
  RegisterClasses([TEventOwner,TEventComponent]);
  lStream:=TMemoryStream.Create;
  lOwner:=TEventOwner.Create(nil);
  try
    lStream.WriteComponent(lOwner);
    FreeAndNil(lOwner);
    lStream.Position:=0;
    lOwner:=TEventOwner(lStream.ReadComponent(nil));
    AssertTrue('tw14798: First event is assigned after reading',Assigned(lOwner.OnFirst));
    AssertTrue('tw14798: Second event is assigned after reading',Assigned(lOwner.OnSecond));
    lOwner.OnFirst(lOwner);
    lOwner.OnSecond(lOwner);
    AssertTrue('tw14798: First event calls its component',lOwner.FFirst.Tag=1);
    AssertTrue('tw14798: Second event calls its component',lOwner.FSecond.Tag=1);
  finally
    lOwner.Free;
    lStream.Free;
    UnRegisterClasses([TEventOwner,TEventComponent]);
  end;
end;


procedure RegisterTests;

var
  P: PSuite;

begin
  P:=AddSuite('Streams',EnsureSuite('Classes'));
  AddTest('OpenMissingFile',@TestOpenMissingFile,P);
  AddTest('NegativePosition',@TestNegativePosition,P);
  AddTest('MemoryOverflow',@TestMemoryOverflow,P);
  AddTest('SetSize',@TestSetSize,P);
{$IFDEF TEST_SHORTREAD}
  AddTest('ShortRead',@TestShortRead,P);
{$ENDIF}
  AddTest('StringEncodings',@TestStringEncodings,P);
  AddTest('StreamAdapter',@TestStreamAdapter,P);
  AddTest('ReadDate',@TestReadDate,P);
  AddTest('ObjectText',@TestObjectText,P);
  AddTest('WideProperty',@TestWideProperty,P);
  AddTest('UTF8Property',@TestUTF8Property,P);
  AddTest('DefineEmptyString',@TestDefineEmptyString,P);
  AddTest('EventProperties',@TestEventProperties,P);
end;


initialization
  RegisterTests;
end.
