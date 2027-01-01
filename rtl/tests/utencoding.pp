unit utencoding;

{$mode objfpc}{$H+}
{$codepage cp1251}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Classes;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, Classes;
{$ENDIF FPC_DOTTEDUNITS}

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  {$IFDEF WINDOWS}WinApi.Windows, {$ENDIF}System.SysConst, System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  {$IFDEF WINDOWS}Windows, {$ENDIF}SysConst, punit, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

{$if declared(seUTF8)}
  {$error The names of a private type of TEncoding are visible}
{$endif}

function CheckCodePage(const B: TBytes; AEncoding: TEncoding): Boolean;
var
  DetectedEncoding: TEncoding;
begin
  DetectedEncoding := nil;
  Result :=
    (TEncoding.GetBufferEncoding(B, DetectedEncoding) <> 0) and
    (DetectedEncoding = AEncoding);
end;

Function DoEncodingTest : TTestString;

const
  UTF8Bytes: array[0..18] of byte = ($EF,$BB,$BF,$D0,$9F,$D1,$80,$D0,$BE,$D0,$B2,$D0,$B5,$D1,$80,$D0,$BA,$D0,$B0);
  UTF16Bytes: array[0..17] of byte = ($FF,$FE,$1F,$04,$40,$04,$3E,$04,$32,$04,$35,$04,$40,$04,$3A,$04,$30,$04);
  UTF16BEBytes: array[0..17] of byte = ($FE,$FF,$04,$1F,$04,$40,$04,$3E,$04,$32,$04,$35,$04,$40,$04,$3A,$04,$30);

type
  TCp1251String = type AnsiString(1251);
  TCp866String = type AnsiString(866);
var
  Cp866Encoding,
  Cp1251Encoding: TEncoding;
  Bytes: TBytes;
  Cp1251String,
  Cp1251String2: TCp1251String;
  Cp866String: Tcp866String;
  S: AnsiString;
  U8: UTF8String;
  U1, U2: UnicodeString;
begin
  Result:='';
  // 1. check various conversions
  Cp866Encoding := TEncoding.GetEncoding('IBM866');
  Cp1251Encoding := TEncoding.GetEncoding('windows-1251');
  Cp1251String := 'Привет земляне!';
  Cp866String := Cp1251String;
  Bytes := Cp1251Encoding.GetBytes(Cp1251String);
  Bytes := TEncoding.Convert(Cp1251Encoding, Cp866Encoding, Bytes);
  SetString(S, PAnsiChar(Bytes), Length(Bytes));
  if not CompareMem(Pointer(S), Pointer(Cp866String), Length(S)) then
    Exit('Error at 1');
  if StringCodePage(S)<>CP_ACP then
    Exit('Error at 11');
  Cp1251String2:=Cp1251String;
  SetString(Cp1251String,pchar(Cp1251String2),length(Cp1251String2));
  if StringCodePage(Cp1251String)<>1251 then
    Exit('Error at 12');
  U1 := Cp866Encoding.GetString(Bytes);
  U2 := TEncoding.Unicode.GetString(TEncoding.Convert(Cp866Encoding, TEncoding.Unicode, Bytes));
  if U1 <> U2 then
    Exit('Error at 2');
  U1 := TEncoding.BigEndianUnicode.GetString(TEncoding.Convert(Cp866Encoding, TEncoding.BigEndianUnicode, Bytes));
  if U1 <> U2 then
    Exit('Error at 3');
  Bytes := TEncoding.Convert(Cp866Encoding, TEncoding.UTF8, Bytes);
  U8 := Cp866String;
  if not CompareMem(Pointer(U8), @Bytes[0], Length(U8)) then
    Exit('Error at 4');
  // 2. check misc functions
  if not (TEncoding.IsStandardEncoding(TEncoding.Unicode) or TEncoding.IsStandardEncoding(TEncoding.UTF8) or TEncoding.IsStandardEncoding(TEncoding.UTF7)) or
    TEncoding.IsStandardEncoding(Cp866Encoding) or TEncoding.IsStandardEncoding(Cp1251Encoding) then
    Exit('Error at 5');
  if Cp866Encoding.EncodingName = '' then
    Exit('Error at 6')
  else if ShowDebugOutput then
    WriteLn(Cp866Encoding.EncodingName);
  if TEncoding.Default.CodePage <> DefaultSystemCodePage then
    Exit('Error at 7');
  // 3. check codepage detection
  SetLength(Bytes, Length(UTF8Bytes));
  Move(UTF8Bytes[0], Bytes[0], Length(UTF8Bytes));
  if not CheckCodePage(Bytes, TEncoding.UTF8) then
    Exit('Error at 8');
  SetLength(Bytes, Length(UTF16Bytes));
  Move(UTF16Bytes[0], Bytes[0], Length(UTF16Bytes));
  if not CheckCodePage(Bytes, TEncoding.Unicode) then
    Exit('Error at 9');
  SetLength(Bytes, Length(UTF16BEBytes));
  Move(UTF16BEBytes[0], Bytes[0], Length(UTF16BEBytes));
  if not CheckCodePage(Bytes, TEncoding.BigEndianUnicode) then
    Exit('Error at 10');
  Cp866Encoding.Free;
  Cp1251Encoding.Free;
  Result:='';
end;

Function DoEncodingTest2 : TTestString;

var
  ACP,StartDefaultSystemCodePage: TSystemCodePage;

begin
  StartDefaultSystemCodePage := DefaultSystemCodePage;
  ACP:=TEncoding.ANSI.CodePage;
  try
    // test creating ANSI when DefaultSystemCodePage is set to non-ANSI
    if DefaultSystemCodePage<>CP_UTF8 then
      DefaultSystemCodePage := CP_UTF8
    else
      DefaultSystemCodePage := 1250;
    if TEncoding.ANSI.CodePage<>ACP then
      Exit('AnsiCodePage changed when setting DefaultSystemCodePage to non-initial value');

    // test default
    DefaultSystemCodePage := StartDefaultSystemCodePage;
    if TEncoding.ANSI.CodePage<>TEncoding.SystemEncoding.CodePage then
      Exit('Ansi codepage not set to UTF8');

    // try utf-8
    DefaultSystemCodePage := CP_UTF8;
    if TEncoding.ANSI.CodePage<>ACP then
      Exit('AnsiCodePage changed when setting DefaultSystemCodePage to UTF8');
    if TEncoding.SystemEncoding.CodePage<>DefaultSystemCodePage then
      Exit('SystemEncoding differs from defaultsystemcodepage');

    // try a different single-byte encoding
    if StartDefaultSystemCodePage=1250 then
      DefaultSystemCodePage := 1251
    else
      DefaultSystemCodePage := 1250;

    if TEncoding.ANSI.CodePage<>ACP then
      Exit('Ansicodepage changed when setting defaultsystemcodepage to different single-byte codepage');
    if TEncoding.SystemEncoding.CodePage<>DefaultSystemCodePage then
      Exit('SystemEncoding not correctly set after changing to different single-byte codepage');

    // try start again
    DefaultSystemCodePage := StartDefaultSystemCodePage;
    if TEncoding.SystemEncoding.CodePage<>DefaultSystemCodePage then
      Exit('Systemencoding codepage not set correct when changing back to original');

  finally
    DefaultSystemCodePage:=StartDefaultSystemCodePage;
  end;
end;


// Returns the code units of aText in hex
function TextToHex(const aText : UnicodeString) : String;

var
  I : Integer;

begin
  Result:='';
  for I:=1 to Length(aText) do
    Result:=Result+IntToHex(Ord(aText[I]),4)+' ';
end;


// Checks that aEncoding decodes aBytes to aExpected
procedure CheckDecodes(const aName : String; aEncoding : TEncoding; const aBytes : TBytes; const aExpected : UnicodeString);

begin
  AssertEquals('tw41804: '+aName,TextToHex(aExpected),TextToHex(aEncoding.GetString(aBytes)));
  AssertEquals('tw41804: '+aName+', GetCharCount',Length(aExpected),aEncoding.GetCharCount(aBytes));
end;


// Checks that aEncoding does not decode aBytes
procedure CheckRejects(const aName : String; aEncoding : TEncoding; const aBytes : TBytes);

var
  lError : String;
  lRaised : Integer;

begin
  AssertEquals('tw41804: '+aName+', GetCharCount',0,aEncoding.GetCharCount(aBytes));
  lError:='';
  try
    aEncoding.GetString(aBytes);
  except
    on E : EEncodingError do
      lError:=E.Message;
  end;
  AssertEquals('tw41804: '+aName+', error of GetString',SNoMappingForUnicodeCharacter,lError);
  lRaised:=0;
  try
    aEncoding.GetChars(aBytes,0,Length(aBytes));
  except
    on E : EEncodingError do
      Inc(lRaised);
  end;
  AssertEquals('tw41804: '+aName+', GetChars raises an exception',1,lRaised);
  try
    TEncoding.Convert(aEncoding,TEncoding.Unicode,aBytes);
  except
    on E : EEncodingError do
      Inc(lRaised);
  end;
  AssertEquals('tw41804: '+aName+', Convert raises an exception',2,lRaised);
end;


// Checks that aEncoding raises an exception for malformed input. Frees aEncoding.
procedure CheckStrict(const aName : String; aEncoding : TEncoding);

begin
  try
    CheckDecodes(aName+' valid 2-byte',aEncoding,TBytes.Create($41,$C3,$A9,$42),'A'#$00E9'B');
    CheckDecodes(aName+' valid 4-byte',aEncoding,TBytes.Create($F0,$9D,$84,$9E),#$D834#$DD1E);
    CheckDecodes(aName+' empty',aEncoding,Nil,'');
    CheckRejects(aName+' stray continuation',aEncoding,TBytes.Create($41,$80,$42));
    CheckRejects(aName+' truncated',aEncoding,TBytes.Create($41,$C3));
    CheckRejects(aName+' overlong 2-byte',aEncoding,TBytes.Create($C0,$AF));
    CheckRejects(aName+' overlong 3-byte',aEncoding,TBytes.Create($E0,$80,$AF));
    CheckRejects(aName+' surrogate',aEncoding,TBytes.Create($ED,$A0,$80));
    CheckRejects(aName+' above U+10FFFF',aEncoding,TBytes.Create($F4,$90,$80,$80));
    CheckRejects(aName+' invalid lead byte',aEncoding,TBytes.Create($41,$FF));
  finally
    aEncoding.Free;
  end;
end;


// Checks that aEncoding replaces malformed input by aReplacement
procedure CheckLenient(const aName : String; aEncoding : TEncoding; aReplacement : UnicodeString);

begin
  CheckDecodes(aName+' valid 2-byte',aEncoding,TBytes.Create($41,$C3,$A9,$42),'A'#$00E9'B');
  CheckDecodes(aName+' stray continuation',aEncoding,TBytes.Create($41,$80,$42),'A'+aReplacement+'B');
  CheckDecodes(aName+' truncated',aEncoding,TBytes.Create($41,$C3),'A'+aReplacement);
end;


procedure TestMalformedUTF8;

const
  MBCSReplacement = {$IFDEF WINDOWS}#$FFFD{$ELSE}'?'{$ENDIF};

var
  lEncoding,lClone : TEncoding;

begin
  CheckLenient('TEncoding.UTF8',TEncoding.UTF8,'?');
  lClone:=Nil;
  lEncoding:=TUTF8Encoding.Create;
  try
    CheckLenient('TUTF8Encoding',lEncoding,'?');
    lClone:=lEncoding.Clone;
    CheckLenient('TUTF8Encoding clone',lClone,'?');
  finally
    lClone.Free;
    lEncoding.Free;
  end;
  lEncoding:=TMBCSEncoding.Create(CP_UTF8);
  try
    CheckLenient('TMBCSEncoding',lEncoding,MBCSReplacement);
  finally
    lEncoding.Free;
  end;
  lEncoding:=TUTF8Encoding.Create(CP_UTF8,MB_ERR_INVALID_CHARS,0);
  lClone:=lEncoding.Clone;
  CheckStrict('Strict TUTF8Encoding',lEncoding);
  CheckStrict('Strict TUTF8Encoding clone',lClone);
  CheckStrict('Strict TMBCSEncoding',TMBCSEncoding.Create(CP_UTF8,MB_ERR_INVALID_CHARS,0));
end;

type
  TString1252 = type AnsiString(1252);

// Checks the characters of a string
procedure CheckChars(const aName: string; const aActual: RawByteString; const aExpected: array of Byte);

var
  I: Integer;

begin
  AssertEquals(aName+': length',Length(aExpected),Length(aActual));
  for I:=0 to High(aExpected) do
    AssertEquals(aName+': character '+IntToStr(I+1),aExpected[I],Ord(aActual[I+1]));
end;


procedure TestConvertCodePage;

const
  EuroSign = UnicodeChar($20AC);

var
  lUTF8: UTF8String;
  l1252: TString1252;
  lRaw: RawByteString;

begin
  lUTF8:=UTF8Encode(EuroSign);
  CheckChars('UTF8Encode',lUTF8,[$E2,$82,$AC]);
  lRaw:=lUTF8;
  SetCodePage(lRaw,1252,True);
  CheckChars('SetCodePage from UTF-8 to 1252',lRaw,[$80]);
  AssertEquals('Code page after SetCodePage',1252,StringCodePage(lRaw));
  l1252:=lUTF8;
  CheckChars('Assign UTF-8 to 1252',l1252,[$80]);
  AssertTrue('UTF-8 to UnicodeString',UnicodeString(lUTF8)=EuroSign);
  AssertTrue('1252 to UnicodeString',UnicodeString(l1252)=EuroSign);
  lUTF8:=l1252;
  CheckChars('Assign 1252 to UTF-8',lUTF8,[$E2,$82,$AC]);
end;



begin
  SysUtilsTest('EncodingTest',@DoEncodingTest);
  SysUtilsTest('EncodingTest2',@DoEncodingTest2);
  SysUtilsTest('EncodingMalformedUTF8',@TestMalformedUTF8);
  SysUtilsTest('ConvertCodePage',@TestConvertCodePage);
end.
