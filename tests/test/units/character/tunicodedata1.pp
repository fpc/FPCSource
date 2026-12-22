{ Checks the unicodedata property tables for every code point against a
  digest of the Unicode 17 data, and spot-checks single properties. }
program tunicodedata1;

{$mode objfpc}{$H+}

uses
  SysUtils, unicodedata;

const
  ExpectedDigest = $D5D462D8;

var
  lDigest : Cardinal;
  lErrors : Integer;

// Add the low aCount bytes of a value to the FNV-1a digest, least significant first.
procedure AddValue(aValue : QWord; aCount : Integer);

var
  lI : Integer;

begin
  for lI := 0 to aCount - 1 do
    begin
    lDigest := (lDigest xor Byte(aValue)) * 16777619;
    aValue := aValue shr 8;
    end;
end;


// Add the UTF-16 code units of a string to the digest.
procedure AddString(const aValue : UnicodeString);

var
  lI : Integer;

begin
  AddValue(Length(aValue), 4);
  for lI := 1 to Length(aValue) do
    AddValue(Word(aValue[lI]), 2);
end;


// Return a code point as a UTF-16 string.
function CodePointString(aCodePoint : UCS4Char) : UnicodeString;

var
  lHigh, lLow : UnicodeChar;

begin
  if aCodePoint <= $FFFF then
    Result := UnicodeChar(Word(aCodePoint))
  else
    begin
    FromUCS4(aCodePoint, lHigh, lLow);
    Result := lHigh + lLow;
    end;
end;


// Return the first code point of a UTF-16 string.
function FirstCodePoint(const aValue : UnicodeString) : UCS4Char;

begin
  if (Length(aValue) > 1) and UnicodeIsSurrogatePair(aValue[1], aValue[2]) then
    Result := ToUCS4(aValue[1], aValue[2])
  else
    Result := Word(aValue[1]);
end;


// Add the properties of one code point to the digest.
procedure AddCodePoint(aCodePoint : UCS4Char);

var
  lProp : PUC_Prop;
  lNumeric : Double;
  lText, lMapped : UnicodeString;

begin
  lProp := GetProps(aCodePoint);
  AddValue(lProp^.Category, 1);
  AddValue(lProp^.C3, 1);
  AddValue(Ord(lProp^.WhiteSpace), 1);
  AddValue(Ord(lProp^.HangulSyllable), 1);
  AddValue(Ord(lProp^.UnifiedIdeograph), 1);
  lNumeric := lProp^.NumericValue;
  AddValue(PQWord(@lNumeric)^, 8);
  if (aCodePoint >= $D800) and (aCodePoint <= $DFFF) then
    Exit;
  lText := CodePointString(aCodePoint);
  if UnicodeToUpper(lText, False, lMapped) <> 0 then
    lMapped := '?';
  AddString(lMapped);
  if UnicodeToLower(lText, False, lMapped) <> 0 then
    lMapped := '?';
  AddString(lMapped);
  AddString(NormalizeNFD(lText));
end;


// Report an error when aValue differs from aExpected.
procedure Check(const aWhat : string; aValue, aExpected : Int64);

begin
  if aValue <> aExpected then
    begin
    WriteLn(aWhat, ': got ', aValue, ', expected ', aExpected);
    Inc(lErrors);
    end;
end;


// Return the lower case of a code point.
function LowerOf(aCodePoint : UCS4Char) : UCS4Char;

var
  lMapped : UnicodeString;

begin
  UnicodeToLower(CodePointString(aCodePoint), False, lMapped);
  Result := FirstCodePoint(lMapped);
end;


// Return the upper case of a code point.
function UpperOf(aCodePoint : UCS4Char) : UCS4Char;

var
  lMapped : UnicodeString;

begin
  UnicodeToUpper(CodePointString(aCodePoint), False, lMapped);
  Result := FirstCodePoint(lMapped);
end;


// Return the length in code units of the canonical decomposition of a code point.
function DecompositionLength(aCodePoint : UCS4Char) : Integer;

begin
  Result := Length(NormalizeNFD(CodePointString(aCodePoint)));
end;


var
  lCodePoint : UCS4Char;

begin
  lErrors := 0;
  Check('Lower case of U+0041', LowerOf($41), $61);
  Check('Upper case of U+00FF', UpperOf($FF), $178);
  Check('Lower case of U+026A upper case U+A7AE', LowerOf($A7AE), $26A);
  Check('Upper case of U+026A', UpperOf($26A), $A7AE);
  Check('Lower case of Deseret U+10400', LowerOf($10400), $10428);
  Check('Upper case of Deseret U+10428', UpperOf($10428), $10400);
  Check('Lower case of Adlam U+1E900', LowerOf($1E900), $1E922);
  Check('Lower case of U+0031 is itself', LowerOf($31), $31);
  Check('Decomposition length of U+00C0', DecompositionLength($C0), 2);
  Check('Decomposition length of U+1E09', DecompositionLength($1E09), 3);
  Check('Decomposition length of U+2FA1D', DecompositionLength($2FA1D), 2);
  Check('Decomposition length of U+105C9', DecompositionLength($105C9), 3);
  Check('Decomposition length of U+0041', DecompositionLength($41), 1);
  Check('Category of U+0897', GetProps(UCS4Char($897))^.Category, UGC_NonSpacingMark);
  Check('Category of U+0378', GetProps(UCS4Char($378))^.Category, UGC_Unassigned);
  Check('Numeric value of U+10D47 times 10', Round(GetProps(UCS4Char($10D47))^.NumericValue * 10), 70);
  Check('Numeric value of U+00BD times 10', Round(GetProps(UCS4Char($BD))^.NumericValue * 10), 5);
  Check('Unified ideograph U+2B739', Ord(GetProps(UCS4Char($2B739))^.UnifiedIdeograph), 1);
  Check('Unified ideograph U+0041', Ord(GetProps(UCS4Char($41))^.UnifiedIdeograph), 0);
  Check('Hangul syllable U+AC00', Ord(GetProps(UCS4Char($AC00))^.HangulSyllable), 1);
  Check('White space U+3000', Ord(GetProps(UCS4Char($3000))^.WhiteSpace), 1);
  Check('Canonical combining class of U+0301', GetProps(UCS4Char($301))^.C3, 230);
  lDigest := 2166136261;
  for lCodePoint := 0 to $10FFFF do
    AddCodePoint(lCodePoint);
  if lDigest <> ExpectedDigest then
    begin
    WriteLn('Digest of all code points: got $', HexStr(lDigest, 8), ', expected $', HexStr(ExpectedDigest, 8));
    Inc(lErrors);
    end;
  if lErrors > 0 then
    Halt(1);
  WriteLn('ok');
end.
