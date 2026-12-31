{ Unit tests for the Character unit and the property tables of UnicodeData. }
unit utcharacter;

{$mode objfpc}{$H+}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  utrtl, System.SysUtils, System.CodePages.unicodedata, System.Character, System.PUnit;
{$ELSE FPC_DOTTEDUNITS}
uses
  utrtl, SysUtils, unicodedata, character, punit;
{$ENDIF FPC_DOTTEDUNITS}

type
  TCharTest = function(AChar: UnicodeChar): Boolean;
  TStringTest = function(const AString: UnicodeString; AIndex: Integer): Boolean;
  TCodePointTest = function(AChar: UCS4Char): Boolean;

const
  Prefix = '012345AZERT ';
  LetterCategories = [TUnicodeCategory.ucUppercaseLetter,TUnicodeCategory.ucLowercaseLetter,
                      TUnicodeCategory.ucTitlecaseLetter,TUnicodeCategory.ucModifierLetter,
                      TUnicodeCategory.ucOtherLetter];
  SeparatorCategories = [TUnicodeCategory.ucSpaceSeparator,TUnicodeCategory.ucLineSeparator,
                         TUnicodeCategory.ucParagraphSeparator];

// Returns the UTF-16 string of a surrogate pair
function Pair(aHigh, aLow: Word): UnicodeString;

begin
  SetLength(Result,2);
  Result[1]:=UnicodeChar(aHigh);
  Result[2]:=UnicodeChar(aLow);
end;


// Checks a test function for all characters from aStart to aEnd
procedure CheckRange(const aName: string; aTest: TCharTest; aStart, aEnd: Word; aExpected: Boolean);

var
  i: Integer;

begin
  for i:=aStart to aEnd do
    if aTest(UnicodeChar(i))<>aExpected then
      FailExit(aName+' of U+'+IntToHex(i,4)+' is '+BoolToStr(not aExpected,True));
end;


// Checks a test function for the characters in aItems
procedure CheckItems(const aName: string; aTest: TCharTest; const aItems: array of Word; aExpected: Boolean);

var
  i: Integer;

begin
  for i:=Low(aItems) to High(aItems) do
    CheckRange(aName,aTest,aItems[i],aItems[i],aExpected);
end;


{ Compares a test function with the category of all code points up to U+1FFFF except the surrogates.
  The string version tests the character in the middle of a string.
  aExact also checks that the function is False for the characters outside aCategories. }
procedure CheckCategories(const aName: string; aCharTest: TCharTest; aStringTest: TStringTest;
  aCodePointTest: TCodePointTest; aCategories: TUnicodeCategorySet; aExact: Boolean = True);

var
  i, lPos: Integer;
  lText: UnicodeString;
  lExpected: Boolean;

begin
  lText:=Prefix+' '+Prefix;
  lPos:=Length(Prefix)+1;
  for i:=0 to $FFFF do
    begin
    if (i>=HIGH_SURROGATE_BEGIN) and (i<=LOW_SURROGATE_END) then
      continue;
    lExpected:=TCharacter.GetUnicodeCategory(UnicodeChar(i)) in aCategories;
    if not (lExpected or aExact) then
      continue;
    lText[lPos]:=UnicodeChar(i);
    if aCharTest(UnicodeChar(i))<>lExpected then
      FailExit(aName+'(char) of U+'+IntToHex(i,4)+' is '+BoolToStr(not lExpected,True));
    if aStringTest(lText,lPos)<>lExpected then
      FailExit(aName+'(string) of U+'+IntToHex(i,4)+' is '+BoolToStr(not lExpected,True));
    if aCodePointTest(UCS4Char(i))<>lExpected then
      FailExit(aName+'(code point) of U+'+IntToHex(i,4)+' is '+BoolToStr(not lExpected,True));
    end;
  for i:=$10000 to $1FFFF do
    begin
    lExpected:=TCharacter.GetUnicodeCategory(UCS4Char(i)) in aCategories;
    if (lExpected or aExact) and (aCodePointTest(UCS4Char(i))<>lExpected) then
      FailExit(aName+'(code point) of U+'+IntToHex(i,4)+' is '+BoolToStr(not lExpected,True));
    end;
end;


procedure TestGetUnicodeCategory;

var
  i, lPos: Integer;
  lText: UnicodeString;

begin
  AssertTrue('U+104A1',TCharacter.GetUnicodeCategory(Pair($D801,$DCA1),1)=TUnicodeCategory.ucDecimalNumber);
  AssertTrue('U+104A3',TCharacter.GetUnicodeCategory(Pair($D801,$DCA3),1)=TUnicodeCategory.ucDecimalNumber);
  AssertTrue('code point U+104A1',TCharacter.GetUnicodeCategory(UCS4Char($104A1))=TUnicodeCategory.ucDecimalNumber);
  lText:=Prefix+' '+Prefix;
  lPos:=Length(Prefix)+1;
  for i:=0 to $FFFF do
    if (i<HIGH_SURROGATE_BEGIN) or (i>LOW_SURROGATE_END) then
      begin
      lText[lPos]:=UnicodeChar(i);
      if TCharacter.GetUnicodeCategory(lText,lPos)<>TCharacter.GetUnicodeCategory(UnicodeChar(i)) then
        FailExit('Different category for string and character U+'+IntToHex(i,4));
      if TCharacter.GetUnicodeCategory(UCS4Char(i))<>TCharacter.GetUnicodeCategory(UnicodeChar(i)) then
        FailExit('Different category for code point and character U+'+IntToHex(i,4));
      end;
  for i:=$10000 to $1FFFF do
    if TCharacter.GetUnicodeCategory(UCS4Char(i))<>TCharacter.GetUnicodeCategory(TCharacter.ConvertFromUtf32(UCS4Char(i)),1) then
      FailExit('Different category for string and code point U+'+IntToHex(i,4));
end;


procedure TestGetNumericValue;

var
  i, lPos: Integer;
  lText: UnicodeString;

begin
  lText:=Prefix+' '+Prefix;
  lPos:=Length(Prefix)+1;
  for i:=0 to 9 do
    begin
    lText[lPos]:=UnicodeChar(Ord('0')+i);
    AssertEquals('character '+IntToStr(i),Double(i),TCharacter.GetNumericValue(lText[lPos]));
    AssertEquals('string with '+IntToStr(i),Double(i),TCharacter.GetNumericValue(lText,lPos));
    end;
  for i:=0 to $FFFF do
    if (i<HIGH_SURROGATE_BEGIN) or (i>LOW_SURROGATE_END) then
      begin
      lText[lPos]:=UnicodeChar(i);
      if TCharacter.GetNumericValue(lText,lPos)<>TCharacter.GetNumericValue(UnicodeChar(i)) then
        FailExit('Different numeric value for string and character U+'+IntToHex(i,4));
      if TCharacter.GetNumericValue(UCS4Char(i))<>TCharacter.GetNumericValue(UnicodeChar(i)) then
        FailExit('Different numeric value for code point and character U+'+IntToHex(i,4));
      end;
  AssertEquals('U+104A1',Double(1),TCharacter.GetNumericValue(Pair($D801,$DCA1),1));
  AssertEquals('U+104A3',Double(3),TCharacter.GetNumericValue(Pair($D801,$DCA3),1));
  AssertEquals('code point U+104A3',Double(3),TCharacter.GetNumericValue(UCS4Char($104A3)));
end;


procedure TestIsControl;

begin
  CheckRange('IsControl',@TCharacter.IsControl,$0000,$001F,True);
  CheckRange('IsControl',@TCharacter.IsControl,$0080,$009F,True);
  CheckRange('IsControl',@TCharacter.IsControl,Ord('a'),Ord('z'),False);
  CheckCategories('IsControl',@TCharacter.IsControl,@TCharacter.IsControl,@TCharacter.IsControl,[TUnicodeCategory.ucControl]);
end;


procedure TestIsDigit;

begin
  CheckRange('IsDigit',@TCharacter.IsDigit,Ord('0'),Ord('9'),True);
  CheckRange('IsDigit',@TCharacter.IsDigit,Ord('a'),Ord('z'),False);
  CheckCategories('IsDigit',@TCharacter.IsDigit,@TCharacter.IsDigit,@TCharacter.IsDigit,[TUnicodeCategory.ucDecimalNumber]);
  AssertTrue('U+104A1',TCharacter.IsDigit(Pair($D801,$DCA1),1));
  AssertTrue('U+104A3',TCharacter.IsDigit(Pair($D801,$DCA3),1));
end;


procedure TestIsLetter;

begin
  CheckRange('IsLetter',@TCharacter.IsLetter,Ord('a'),Ord('z'),True);
  CheckRange('IsLetter',@TCharacter.IsLetter,Ord('A'),Ord('Z'),True);
  CheckRange('IsLetter',@TCharacter.IsLetter,Ord('0'),Ord('9'),False);
  CheckCategories('IsLetter',@TCharacter.IsLetter,@TCharacter.IsLetter,@TCharacter.IsLetter,LetterCategories);
  AssertTrue('U+1D575',TCharacter.IsLetter(Pair($D835,$DD75),1));
  AssertFalse('U+1D7ED',TCharacter.IsLetter(Pair($D835,$DFED),1));
end;


procedure TestIsLetterOrDigit;

begin
  CheckRange('IsLetterOrDigit',@TCharacter.IsLetterOrDigit,Ord('a'),Ord('z'),True);
  CheckRange('IsLetterOrDigit',@TCharacter.IsLetterOrDigit,Ord('A'),Ord('Z'),True);
  CheckRange('IsLetterOrDigit',@TCharacter.IsLetterOrDigit,Ord('0'),Ord('9'),True);
  CheckCategories('IsLetterOrDigit',@TCharacter.IsLetterOrDigit,@TCharacter.IsLetterOrDigit,@TCharacter.IsLetterOrDigit,
    LetterCategories+[TUnicodeCategory.ucDecimalNumber,TUnicodeCategory.ucLetterNumber]);
  AssertTrue('U+1D575',TCharacter.IsLetterOrDigit(Pair($D835,$DD75),1));
  AssertTrue('U+1D7ED',TCharacter.IsLetterOrDigit(Pair($D835,$DFED),1));
  AssertFalse('U+1F000',TCharacter.IsLetterOrDigit(Pair($D83C,$DC00),1));
end;


procedure TestIsLower;

begin
  CheckRange('IsLower',@TCharacter.IsLower,Ord('a'),Ord('z'),True);
  CheckRange('IsLower',@TCharacter.IsLower,Ord('A'),Ord('Z'),False);
  CheckCategories('IsLower',@TCharacter.IsLower,@TCharacter.IsLower,@TCharacter.IsLower,[TUnicodeCategory.ucLowercaseLetter]);
  AssertTrue('U+1D7CB',TCharacter.IsLower(Pair($D835,$DFCB),1));
  AssertFalse('U+1D7ED',TCharacter.IsLower(Pair($D835,$DFED),1));
end;


procedure TestIsUpper;

begin
  CheckRange('IsUpper',@TCharacter.IsUpper,Ord('A'),Ord('Z'),True);
  CheckRange('IsUpper',@TCharacter.IsUpper,Ord('a'),Ord('z'),False);
  CheckCategories('IsUpper',@TCharacter.IsUpper,@TCharacter.IsUpper,@TCharacter.IsUpper,[TUnicodeCategory.ucUppercaseLetter]);
end;


procedure TestIsNumber;

begin
  CheckRange('IsNumber',@TCharacter.IsNumber,Ord('0'),Ord('9'),True);
  CheckCategories('IsNumber',@TCharacter.IsNumber,@TCharacter.IsNumber,@TCharacter.IsNumber,
    [TUnicodeCategory.ucDecimalNumber,TUnicodeCategory.ucLetterNumber,TUnicodeCategory.ucOtherNumber]);
end;


procedure TestIsPunctuation;

const
  Punctuation: array[0..30] of Word = (
    $0021, $0022, $0023, $0025, $0026, $0027, $0028, $0029, $002A, $002C, $002D, $002E, $002F, $003A, $003B,
    $003F, $0040, $005B, $005C, $005D, $005F, $007B, $007D, $00A1, $00AB, $00B7, $00BB, $00BF, $037E, $0589, $058A);

begin
  CheckItems('IsPunctuation',@TCharacter.IsPunctuation,Punctuation,True);
  CheckRange('IsPunctuation',@TCharacter.IsPunctuation,$055A,$055F,True);
  CheckRange('IsPunctuation',@TCharacter.IsPunctuation,$FF5F,$FF65,True);
  CheckCategories('IsPunctuation',@TCharacter.IsPunctuation,@TCharacter.IsPunctuation,@TCharacter.IsPunctuation,
    [TUnicodeCategory.ucConnectPunctuation,TUnicodeCategory.ucDashPunctuation,TUnicodeCategory.ucOpenPunctuation,
     TUnicodeCategory.ucClosePunctuation,TUnicodeCategory.ucInitialPunctuation,TUnicodeCategory.ucFinalPunctuation,
     TUnicodeCategory.ucOtherPunctuation]);
end;


procedure TestIsSeparator;

begin
  CheckItems('IsSeparator',@TCharacter.IsSeparator,[$0020,$2028,$2029],True);
  CheckItems('IsSeparator',@TCharacter.IsSeparator,[$000A,$000C,$000D],False);
  CheckCategories('IsSeparator',@TCharacter.IsSeparator,@TCharacter.IsSeparator,@TCharacter.IsSeparator,SeparatorCategories);
end;


procedure TestIsSymbol;

const
  Currencies: array[0..16] of Word = (
    $0024, $00A2, $00A3, $00A4, $00A5, $060B, $09F2, $09F3, $09FB, $0AF1, $0BF9, $0E3F, $17DB, $A838, $FDFC, $20A4, $20AC);

begin
  CheckItems('IsSymbol',@TCharacter.IsSymbol,Currencies,True);
  CheckRange('IsSymbol',@TCharacter.IsSymbol,$FFE0,$FFE6,True);
  CheckCategories('IsSymbol',@TCharacter.IsSymbol,@TCharacter.IsSymbol,@TCharacter.IsSymbol,
    [TUnicodeCategory.ucMathSymbol,TUnicodeCategory.ucCurrencySymbol,TUnicodeCategory.ucModifierSymbol,
     TUnicodeCategory.ucOtherSymbol]);
end;


procedure TestIsWhiteSpace;

begin
  CheckItems('IsWhiteSpace',@TCharacter.IsWhiteSpace,[$0020,$0085,$00A0,$1680,$2028,$2029,$202F,$205F,$3000],True);
  CheckRange('IsWhiteSpace',@TCharacter.IsWhiteSpace,$2000,$200A,True);
  CheckRange('IsWhiteSpace',@TCharacter.IsWhiteSpace,$0009,$000D,True);
  CheckRange('IsWhiteSpace',@TCharacter.IsWhiteSpace,Ord('0'),Ord('z'),False);
  CheckCategories('IsWhiteSpace',@TCharacter.IsWhiteSpace,@TCharacter.IsWhiteSpace,@TCharacter.IsWhiteSpace,
    SeparatorCategories,False);
end;


procedure TestIsSurrogate;

var
  i: Integer;

begin
  CheckRange('IsSurrogate',@TCharacter.IsSurrogate,$0000,$D7FF,False);
  CheckRange('IsSurrogate',@TCharacter.IsSurrogate,$D800,$DFFF,True);
  CheckRange('IsSurrogate',@TCharacter.IsSurrogate,$E000,$FFFF,False);
  for i:=0 to $FFFF do
    if (TCharacter.GetUnicodeCategory(UnicodeChar(i))=TUnicodeCategory.ucSurrogate)<>((i>=$D800) and (i<=$DFFF)) then
      FailExit('Surrogate category of U+'+IntToHex(i,4));
  CheckRange('IsHighSurrogate',@TCharacter.IsHighSurrogate,$0000,$D7FF,False);
  CheckRange('IsHighSurrogate',@TCharacter.IsHighSurrogate,HIGH_SURROGATE_BEGIN,HIGH_SURROGATE_END,True);
  CheckRange('IsHighSurrogate',@TCharacter.IsHighSurrogate,LOW_SURROGATE_BEGIN,$FFFF,False);
  CheckRange('IsLowSurrogate',@TCharacter.IsLowSurrogate,$0000,HIGH_SURROGATE_END,False);
  CheckRange('IsLowSurrogate',@TCharacter.IsLowSurrogate,LOW_SURROGATE_BEGIN,LOW_SURROGATE_END,True);
  CheckRange('IsLowSurrogate',@TCharacter.IsLowSurrogate,$E000,$FFFF,False);
end;


// Checks both versions of IsSurrogatePair for a pair of characters
procedure CheckPair(aHigh, aLow: Word; var aText: UnicodeString);

var
  lExpected: Boolean;

begin
  lExpected:=(aHigh>=HIGH_SURROGATE_BEGIN) and (aHigh<=HIGH_SURROGATE_END) and
             (aLow>=LOW_SURROGATE_BEGIN) and (aLow<=LOW_SURROGATE_END);
  if TCharacter.IsSurrogatePair(UnicodeChar(aHigh),UnicodeChar(aLow))<>lExpected then
    FailExit('IsSurrogatePair(char) of '+IntToHex(aHigh,4)+' '+IntToHex(aLow,4)+' is '+BoolToStr(not lExpected,True));
  aText[3]:=UnicodeChar(aHigh);
  aText[4]:=UnicodeChar(aLow);
  if TCharacter.IsSurrogatePair(aText,3)<>lExpected then
    FailExit('IsSurrogatePair(string) of '+IntToHex(aHigh,4)+' '+IntToHex(aLow,4)+' is '+BoolToStr(not lExpected,True));
end;


procedure TestIsSurrogatePair;

const
  Step = 64;
  Boundaries: array[0..15] of Word = (
    $0000, $0001, $D7FE, $D7FF, $D800, $D801, $DBFE, $DBFF,
    $DC00, $DC01, $DFFE, $DFFF, $E000, $E001, $FFFE, $FFFF);

var
  i, j: Integer;
  lText: UnicodeString;

begin
  lText:='azerty12345';
  for i:=HIGH_SURROGATE_BEGIN to HIGH_SURROGATE_END do
    for j:=LOW_SURROGATE_BEGIN to LOW_SURROGATE_END do
      CheckPair(i,j,lText);
  for i:=0 to $FFFF div Step do
    for j:=0 to $FFFF div Step do
      CheckPair(i*Step,j*Step,lText);
  for i:=Low(Boundaries) to High(Boundaries) do
    for j:=Low(Boundaries) to High(Boundaries) do
      CheckPair(Boundaries[i],Boundaries[j],lText);
end;


procedure TestToLower;

var
  i: Integer;

begin
  for i:=Ord('A') to Ord('Z') do
    begin
    AssertEquals('character '+Chr(i),i+32,Ord(TCharacter.ToLower(UnicodeChar(i))));
    AssertEquals('character '+Chr(i+32),i+32,Ord(TCharacter.ToLower(UnicodeChar(i+32))));
    end;
  for i:=Ord('0') to Ord('9') do
    AssertEquals('character '+Chr(i),i,Ord(TCharacter.ToLower(UnicodeChar(i))));
  for i:=0 to $FFFF do
    if (TCharacter.GetUnicodeCategory(UnicodeChar(i))=TUnicodeCategory.ucLowercaseLetter)
       and (TCharacter.ToLower(UnicodeChar(i))<>UnicodeChar(i)) then
      FailExit('ToLower changes the lowercase letter U+'+IntToHex(i,4));
  AssertEquals('lowercase string',UnicodeString('azerty'),TCharacter.ToLower(UnicodeString('azerty')));
  AssertEquals('digits',UnicodeString('0123456789'),TCharacter.ToLower(UnicodeString('0123456789')));
  AssertEquals('uppercase string',UnicodeString('azerty'),TCharacter.ToLower(UnicodeString('AZERTY')));
  AssertEquals('mixed string',UnicodeString('azerty'),TCharacter.ToLower(UnicodeString('AzERty')));
  AssertTrue('U+10428',TCharacter.ToLower(Pair($D801,$DC28))=Pair($D801,$DC28));
  AssertTrue('U+10421',TCharacter.ToLower(Pair($D801,$DC21))=Pair($D801,$DC49));
  AssertEquals('code point U+0041',Cardinal($61),Cardinal(TCharacter.ToLower(UCS4Char($41))));
  AssertEquals('code point U+0031',Cardinal($31),Cardinal(TCharacter.ToLower(UCS4Char($31))));
  AssertEquals('code point U+10421',Cardinal($10449),Cardinal(TCharacter.ToLower(UCS4Char($10421))));
end;


procedure TestToUpper;

var
  i: Integer;

begin
  for i:=Ord('A') to Ord('Z') do
    begin
    AssertEquals('character '+Chr(i),i,Ord(TCharacter.ToUpper(UnicodeChar(i))));
    AssertEquals('character '+Chr(i+32),i,Ord(TCharacter.ToUpper(UnicodeChar(i+32))));
    AssertEquals('string '+Chr(i),UnicodeString(UnicodeChar(i)),TCharacter.ToUpper(UnicodeString(UnicodeChar(i))));
    AssertEquals('string '+Chr(i+32),UnicodeString(UnicodeChar(i)),TCharacter.ToUpper(UnicodeString(UnicodeChar(i+32))));
    end;
  for i:=Ord('0') to Ord('9') do
    begin
    AssertEquals('character '+Chr(i),i,Ord(TCharacter.ToUpper(UnicodeChar(i))));
    AssertEquals('string '+Chr(i),UnicodeString(UnicodeChar(i)),TCharacter.ToUpper(UnicodeString(UnicodeChar(i))));
    end;
  for i:=0 to $FFFF do
    if (TCharacter.GetUnicodeCategory(UnicodeChar(i))=TUnicodeCategory.ucUppercaseLetter)
       and (TCharacter.ToUpper(UnicodeChar(i))<>UnicodeChar(i)) then
      FailExit('ToUpper changes the uppercase letter U+'+IntToHex(i,4));
  AssertEquals('lowercase string',UnicodeString('AZERTY'),TCharacter.ToUpper(UnicodeString('azerty')));
  AssertEquals('uppercase string',UnicodeString('AZERTY'),TCharacter.ToUpper(UnicodeString('AZERTY')));
  AssertEquals('mixed string',UnicodeString('AZERTY'),TCharacter.ToUpper(UnicodeString('AzERty')));
  AssertTrue('U+10416',TCharacter.ToUpper(Pair($D801,$DC16))=Pair($D801,$DC16));
  AssertTrue('U+10440',TCharacter.ToUpper(Pair($D801,$DC40))=Pair($D801,$DC18));
  AssertEquals('code point U+0061',Cardinal($41),Cardinal(TCharacter.ToUpper(UCS4Char($61))));
  AssertEquals('code point U+0031',Cardinal($31),Cardinal(TCharacter.ToUpper(UCS4Char($31))));
  AssertEquals('code point U+10440',Cardinal($10418),Cardinal(TCharacter.ToUpper(UCS4Char($10440))));
end;


// Returns the class name of the exception raised by ConvertToUtf32 for index 1 of aText
function ConvertStringError(const aText: UnicodeString): string;

begin
  Result:='';
  try
    TCharacter.ConvertToUtf32(aText,1);
  except
    on E: Exception do
      Result:=E.ClassName;
  end;
end;


// Returns the class name of the exception raised by ConvertToUtf32 for a pair of characters
function ConvertPairError(aHigh, aLow: UnicodeChar): string;

begin
  Result:='';
  try
    TCharacter.ConvertToUtf32(aHigh,aLow);
  except
    on E: Exception do
      Result:=E.ClassName;
  end;
end;


procedure TestConvertUtf32;

var
  lText: UnicodeString;
  lLength: Integer;

begin
  lText:=TCharacter.ConvertFromUtf32($1D52D);
  AssertEquals('length of U+1D52D',2,Length(lText));
  AssertTrue('high surrogate of U+1D52D',TCharacter.IsHighSurrogate(lText[1]));
  AssertTrue('low surrogate of U+1D52D',TCharacter.IsLowSurrogate(lText[2]));
  AssertEquals('U+1D52D from a string',Cardinal($1D52D),Cardinal(TCharacter.ConvertToUtf32(lText,1)));
  AssertEquals('U+1D52D from a string with length',Cardinal($1D52D),Cardinal(TCharacter.ConvertToUtf32(lText,1,lLength)));
  AssertEquals('length returned for U+1D52D',2,lLength);
  AssertEquals('U+1D52D from a pair',Cardinal($1D52D),Cardinal(TCharacter.ConvertToUtf32(lText[1],lText[2])));
  SetLength(lText,1);
  AssertEquals('incomplete pair','EArgumentException',ConvertStringError(lText));
  AssertEquals('empty string','EArgumentOutOfRangeException',ConvertStringError(''));
  AssertEquals('no surrogates','EArgumentOutOfRangeException',ConvertPairError(#1,#2));
  AssertEquals('no low surrogate','EArgumentOutOfRangeException',ConvertPairError(UnicodeChar($D800),#2));
end;


// Returns the first code point of a UTF-16 string
function FirstCodePoint(const aText: UnicodeString): Cardinal;

begin
  if (Length(aText)>1) and UnicodeIsSurrogatePair(aText[1],aText[2]) then
    Result:=Cardinal(ToUCS4(aText[1],aText[2]))
  else
    Result:=Ord(aText[1]);
end;


// Returns a code point as a UTF-16 string
function CodePointString(aCodePoint: Cardinal): UnicodeString;

var
  lHigh, lLow: UnicodeChar;

begin
  if aCodePoint<=$FFFF then
    Result:=UnicodeChar(Word(aCodePoint))
  else
    begin
    FromUCS4(UCS4Char(aCodePoint),lHigh,lLow);
    Result:=Pair(Ord(lHigh),Ord(lLow));
    end;
end;


// Returns the lower case of a code point
function LowerOf(aCodePoint: Cardinal): Cardinal;

var
  lMapped: UnicodeString;

begin
  UnicodeToLower(CodePointString(aCodePoint),False,lMapped);
  Result:=FirstCodePoint(lMapped);
end;


// Returns the upper case of a code point
function UpperOf(aCodePoint: Cardinal): Cardinal;

var
  lMapped: UnicodeString;

begin
  UnicodeToUpper(CodePointString(aCodePoint),False,lMapped);
  Result:=FirstCodePoint(lMapped);
end;


// Returns the length in code units of the canonical decomposition of a code point
function DecompositionLength(aCodePoint: Cardinal): Integer;

begin
  Result:=Length(NormalizeNFD(CodePointString(aCodePoint)));
end;


procedure TestDataProperties;

begin
  AssertEquals('lower case of U+0041',Cardinal($61),LowerOf($41));
  AssertEquals('upper case of U+00FF',Cardinal($178),UpperOf($FF));
  AssertEquals('lower case of U+A7AE',Cardinal($26A),LowerOf($A7AE));
  AssertEquals('upper case of U+026A',Cardinal($A7AE),UpperOf($26A));
  AssertEquals('lower case of Deseret U+10400',Cardinal($10428),LowerOf($10400));
  AssertEquals('upper case of Deseret U+10428',Cardinal($10400),UpperOf($10428));
  AssertEquals('lower case of Adlam U+1E900',Cardinal($1E922),LowerOf($1E900));
  AssertEquals('lower case of U+0031 is itself',Cardinal($31),LowerOf($31));
  AssertEquals('decomposition length of U+00C0',2,DecompositionLength($C0));
  AssertEquals('decomposition length of U+1E09',3,DecompositionLength($1E09));
  AssertEquals('decomposition length of U+2FA1D',2,DecompositionLength($2FA1D));
  AssertEquals('decomposition length of U+105C9',3,DecompositionLength($105C9));
  AssertEquals('decomposition length of U+0041',1,DecompositionLength($41));
  AssertEquals('category of U+0897',UGC_NonSpacingMark,GetProps(UCS4Char($897))^.Category);
  AssertEquals('category of U+0378',UGC_Unassigned,GetProps(UCS4Char($378))^.Category);
  AssertEquals('numeric value of U+10D47 times 10',70,Round(GetProps(UCS4Char($10D47))^.NumericValue*10));
  AssertEquals('numeric value of U+00BD times 10',5,Round(GetProps(UCS4Char($BD))^.NumericValue*10));
  AssertTrue('unified ideograph U+2B739',GetProps(UCS4Char($2B739))^.UnifiedIdeograph);
  AssertFalse('unified ideograph U+0041',GetProps(UCS4Char($41))^.UnifiedIdeograph);
  AssertTrue('Hangul syllable U+AC00',GetProps(UCS4Char($AC00))^.HangulSyllable);
  AssertTrue('white space U+3000',GetProps(UCS4Char($3000))^.WhiteSpace);
  AssertEquals('canonical combining class of U+0301',230,GetProps(UCS4Char($301))^.C3);
end;


{$PUSH}
{$Q-}{$R-}

// Adds the low aCount bytes of a value to an FNV-1a digest, least significant first
procedure AddValue(var aDigest: Cardinal; aValue: QWord; aCount: Integer);

var
  i: Integer;

begin
  for i:=1 to aCount do
    begin
    aDigest:=Cardinal((aDigest xor Byte(aValue))*16777619);
    aValue:=aValue shr 8;
    end;
end;

{$POP}


// Adds the UTF-16 code units of a string to a digest
procedure AddString(var aDigest: Cardinal; const aText: UnicodeString);

var
  i: Integer;

begin
  AddValue(aDigest,Length(aText),4);
  for i:=1 to Length(aText) do
    AddValue(aDigest,Ord(aText[i]),2);
end;


// Adds the properties of a code point to a digest
procedure AddCodePoint(var aDigest: Cardinal; aCodePoint: Cardinal);

var
  lProp: PUC_Prop;
  lNumeric: Double;
  lText, lMapped: UnicodeString;

begin
  lProp:=GetProps(UCS4Char(aCodePoint));
  AddValue(aDigest,lProp^.Category,1);
  AddValue(aDigest,lProp^.C3,1);
  AddValue(aDigest,Ord(lProp^.WhiteSpace),1);
  AddValue(aDigest,Ord(lProp^.HangulSyllable),1);
  AddValue(aDigest,Ord(lProp^.UnifiedIdeograph),1);
  lNumeric:=lProp^.NumericValue;
  AddValue(aDigest,PQWord(@lNumeric)^,8);
  if (aCodePoint>=$D800) and (aCodePoint<=$DFFF) then
    exit;
  lText:=CodePointString(aCodePoint);
  if UnicodeToUpper(lText,False,lMapped)<>0 then
    lMapped:='?';
  AddString(aDigest,lMapped);
  if UnicodeToLower(lText,False,lMapped)<>0 then
    lMapped:='?';
  AddString(aDigest,lMapped);
  AddString(aDigest,NormalizeNFD(lText));
end;


procedure TestDataDigest;

const
  ExpectedDigest = Cardinal($D5D462D8);

var
  lCodePoint: LongInt;
  lDigest: Cardinal;

begin
  lDigest:=2166136261;
  for lCodePoint:=0 to $10FFFF do
    AddCodePoint(lDigest,lCodePoint);
  AssertEquals('digest of the Unicode 17 properties of all code points',HexStr(ExpectedDigest,8),HexStr(lDigest,8));
end;


// Registers the tests
procedure RegisterTests;

var
  P, S: PSuite;

begin
  P:=EnsureSuite('Character');
  AddTest('GetUnicodeCategory',@TestGetUnicodeCategory,P);
  AddTest('GetNumericValue',@TestGetNumericValue,P);
  AddTest('IsControl',@TestIsControl,P);
  AddTest('IsDigit',@TestIsDigit,P);
  AddTest('IsLetter',@TestIsLetter,P);
  AddTest('IsLetterOrDigit',@TestIsLetterOrDigit,P);
  AddTest('IsLower',@TestIsLower,P);
  AddTest('IsUpper',@TestIsUpper,P);
  AddTest('IsNumber',@TestIsNumber,P);
  AddTest('IsPunctuation',@TestIsPunctuation,P);
  AddTest('IsSeparator',@TestIsSeparator,P);
  AddTest('IsSymbol',@TestIsSymbol,P);
  AddTest('IsWhiteSpace',@TestIsWhiteSpace,P);
  AddTest('IsSurrogate',@TestIsSurrogate,P);
  AddTest('IsSurrogatePair',@TestIsSurrogatePair,P);
  AddTest('ToLower',@TestToLower,P);
  AddTest('ToUpper',@TestToUpper,P);
  AddTest('ConvertUtf32',@TestConvertUtf32,P);
  S:=AddSuite('UnicodeData',P);
  AddTest('Properties',@TestDataProperties,S);
  AddTest('Digest',@TestDataDigest,S);
end;


initialization
  RegisterTests;
end.
