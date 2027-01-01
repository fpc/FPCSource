{ Tests of FPWideString with the DUCET collation: conversion between code pages,
  upper and lower case, comparison and the Unicode Collation Algorithm. }
unit utfpwidestring;

{$mode objfpc}{$H+}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.PUnit, utrtl, System.CodePages.unicodedata, System.Unicode.Unicodeducet,
  System.FPWideString, System.CodePages.CP850, System.CodePages.CP866, System.CodePages.CP1251,
  System.CodePages.CP1252, System.CodePages.CP1253;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, punit, utrtl, unicodedata, unicodeducet,
  fpwidestring, cp850, cp866, cp1251,
  cp1252, cp1253;
{$ENDIF FPC_DOTTEDUNITS}

type
  TString850 = type AnsiString(850);
  TString866 = type AnsiString(866);
  TString1251 = type AnsiString(1251);
  TString1252 = type AnsiString(1252);
  TString1253 = type AnsiString(1253);

  TCasePair = record
    Lower, Upper : UnicodeString;
  end;

  // Result: sign of the comparison, or NotEqual
  TOptionCheck = record
    Left, Right : UnicodeString;
    Options : TCompareOptions;
    Expected : Integer;
  end;

const
  Euro = #$20AC;
  NotEqual = 2;

  // The surrogate pair in these strings has no case, the last pairs have an incomplete surrogate pair
  CasePairs : array[0..4] of TCasePair = (
    (Lower : 'a'#$00E9#$0000#$00E8#$00E0#$0142#$D87E#$DC04; Upper : 'A'#$00C9#$0000#$00C8#$00C0#$0141#$D87E#$DC04),
    (Lower : 'a'#$00E9#$00E8#$00E0#$0142#$D87E#$DC04; Upper : 'A'#$00C9#$00C8#$00C0#$0141#$D87E#$DC04),
    (Lower : 'a'#$00E9#$0000#$00E8#$00E0#$0142#$D87E#$DC04#$00F6; Upper : 'A'#$00C9#$0000#$00C8#$00C0#$0141#$D87E#$DC04#$00D6),
    (Lower : 'a'#$00E9#$0000#$00E8#$00E0#$0142#$D87E; Upper : 'A'#$00C9#$0000#$00C8#$00C0#$0141#$D87E),
    (Lower : 'a'#$00E9#$0000#$00E8#$00E0#$0142#$D87E'j'; Upper : 'A'#$00C9#$0000#$00C8#$00C0#$0141#$D87E'J')
  );

  AllOptions = [Low(TCompareOption)..High(TCompareOption)];

  OptionChecks : array[0..44] of TOptionCheck = (
    (Left : 'a.b!c'; Right : 'abc'; Options : []; Expected : 0),
    (Left : 'r'#$00E9'sum'#$00E9; Right : 'resume'; Options : []; Expected : NotEqual),
    (Left : 'r'#$00E9'sum'#$00E9; Right : 'resume'; Options : [coIgnoreNonSpace]; Expected : 0),
    (Left : 'r'#$00E9'sum'#$00E9; Right : 'resume'; Options : [coLingIgnoreDiacritic]; Expected : 0),
    (Left : 're'#$0301'sume'#$0301; Right : 'resume'; Options : [coIgnoreNonSpace]; Expected : 0),
    (Left : 're'#$0301'sume'#$0301; Right : 'r'#$00E9'sum'#$00E9; Options : [coIgnoreNonSpace]; Expected : 0),
    (Left : 'R'#$00C9'SUM'#$00C9; Right : 'resume'; Options : [coIgnoreCase,coIgnoreNonSpace]; Expected : 0),
    (Left : 'r'#$00E9'sum'#$00E9; Right : 'resumf'; Options : [coIgnoreNonSpace]; Expected : -1),
    (Left : #$00F8; Right : 'o'; Options : [coIgnoreNonSpace]; Expected : 0),
    (Left : 'R'#$00C9'SUM'#$00C9; Right : 'resume'; Options : [coIgnoreNonSpace]; Expected : NotEqual),
    // Hiragana and katakana
    (Left : #$304B#$306A; Right : #$30AB#$30CA; Options : []; Expected : NotEqual),
    (Left : #$304B#$306A; Right : #$30AB#$30CA; Options : [coIgnoreKanaType]; Expected : 0),
    // Full width letters and half width katakana
    (Left : #$FF21#$FF22#$FF23; Right : 'ABC'; Options : []; Expected : NotEqual),
    (Left : #$FF21#$FF22#$FF23; Right : 'ABC'; Options : [coIgnoreWidth]; Expected : 0),
    (Left : #$FF21#$FF22#$FF23; Right : 'abc'; Options : [coIgnoreWidth,coIgnoreCase]; Expected : 0),
    (Left : #$FF76#$FF85; Right : #$30AB#$30CA; Options : []; Expected : NotEqual),
    (Left : #$FF76#$FF85; Right : #$30AB#$30CA; Options : [coIgnoreWidth]; Expected : 0),
    (Left : #$FF76#$FF85; Right : #$304B#$306A; Options : [coIgnoreWidth,coIgnoreKanaType]; Expected : 0),
    // Symbols, the surrogate pairs are an emoji and a mathematical bold A
    (Left : 'a.b!c'; Right : 'abc'; Options : [coIgnoreSymbols]; Expected : 0),
    (Left : 'a-b'; Right : 'ab'; Options : [coIgnoreSymbols]; Expected : 0),
    (Left : 'ab.'; Right : 'ac'; Options : [coIgnoreSymbols]; Expected : -1),
    (Left : 'a'#$20AC'b'; Right : 'ab'; Options : []; Expected : NotEqual),
    (Left : 'a'#$20AC'b'; Right : 'ab'; Options : [coIgnoreSymbols]; Expected : 0),
    (Left : 'a'#$D83D#$DE00'b'; Right : 'ab'; Options : [coIgnoreSymbols]; Expected : 0),
    (Left : 'a b'; Right : 'ab'; Options : [coIgnoreSymbols]; Expected : 0),
    (Left : #$D835#$DC00; Right : #$D835#$DC00; Options : [coIgnoreSymbols]; Expected : 0),
    (Left : #$D835#$DC00; Right : ''; Options : [coIgnoreSymbols]; Expected : 1),
    // Digits
    (Left : 'file2'; Right : 'file10'; Options : []; Expected : 1),
    (Left : 'file2'; Right : 'file10'; Options : [coDigitAsNumbers]; Expected : -1),
    (Left : 'file10'; Right : 'file10'; Options : [coDigitAsNumbers]; Expected : 0),
    (Left : 'x9'; Right : 'x10'; Options : [coDigitAsNumbers]; Expected : -1),
    (Left : 'a2b10'; Right : 'a2b9'; Options : [coDigitAsNumbers]; Expected : 1),
    (Left : 'file10a'; Right : 'file10b'; Options : [coDigitAsNumbers]; Expected : -1),
    (Left : 'FILE2'; Right : 'file10'; Options : [coDigitAsNumbers,coIgnoreCase]; Expected : -1),
    // Case
    (Left : 'abc'; Right : 'ABC'; Options : []; Expected : NotEqual),
    (Left : 'abc'; Right : 'ABC'; Options : [coIgnoreCase]; Expected : 0),
    (Left : 'abc'; Right : 'ABC'; Options : [coIgnoreCase,coLingCasing]; Expected : 0),
    (Left : 'abc'; Right : 'abd'; Options : [coLingCasing]; Expected : -1),
    // Punctuation
    (Left : 'co-op'; Right : 'coat'; Options : []; Expected : 1),
    (Left : 'co-op'; Right : 'coat'; Options : [coStringSort]; Expected : -1),
    // Empty strings and all options
    (Left : ''; Right : ''; Options : []; Expected : 0),
    (Left : 'a'; Right : ''; Options : []; Expected : 1),
    (Left : ''; Right : 'a'; Options : []; Expected : -1),
    (Left : 'abc'; Right : 'abd'; Options : AllOptions; Expected : -1),
    (Left : ''; Right : ''; Options : AllOptions; Expected : 0)
  );

// Returns the bytes of a string in hexadecimal notation
Function BytesText(Const S : RawByteString) : AnsiString;

var
  I : Integer;

begin
  Result:='';
  for I:=1 to Length(S) do
    Result:=Result+AnsiString(HexStr(Ord(S[I]),2))+' ';
end;


// Returns the UTF-16 code units of a string in hexadecimal notation
Function UnitsText(Const S : UnicodeString) : AnsiString;

var
  I : Integer;

begin
  Result:='';
  for I:=1 to Length(S) do
    Result:=Result+AnsiString(HexStr(Ord(S[I]),4))+' ';
end;


// Checks the bytes of a string, regardless of its code page
Function CheckBytes(Const Msg : TTestString; Const Expected, Actual : RawByteString) : Boolean;

begin
  Result:=AssertEquals(Msg,BytesText(Expected),BytesText(Actual));
end;


// Checks the code units of a string
Function CheckUnits(Const Msg : TTestString; Const Expected, Actual : UnicodeString) : Boolean;

begin
  Result:=AssertEquals(Msg,UnitsText(Expected),UnitsText(Actual));
end;


// Checks the code page of a string
Function CheckCodePage(Const Msg : TTestString; Expected : TSystemCodePage; Const Actual : RawByteString) : Boolean;

begin
  Result:=AssertEquals(Msg,Integer(Expected),Integer(StringCodePage(Actual)));
end;


Function Sign(Value : PtrInt) : Integer;

begin
  Result:=Ord(Value>0)-Ord(Value<0);
end;


Function TestAnsiUnicode : TTestString;

var
  W,W2 : WideString;
  U,U2 : UnicodeString;
  A : AnsiString;
  I : Integer;

begin
  Result:='';
  A:='A';
  W:=A;
  if not CheckUnits('AnsiString to WideString','A',W) then exit;
  U:=A;
  if not CheckUnits('AnsiString to UnicodeString','A',U) then exit;
  A:='';
  A:=W;
  if not CheckBytes('WideString to AnsiString','A',A) then exit;
  A:='';
  A:=U;
  if not CheckBytes('UnicodeString to AnsiString','A',A) then exit;
  SetLength(W,1000);
  SetLength(U,1000);
  for I:=1 to 1000 do
    begin
    W[I]:=WideChar(I);
    U[I]:=WideChar(I);
    end;
  for I:=1 to 10 do
    begin
    A:=W;
    W2:=A;
    A:=U;
    U2:=A;
    end;
  if not CheckUnits('ASCII characters of a long WideString',Copy(W,1,127),Copy(W2,1,127)) then exit;
  CheckUnits('ASCII characters of a long UnicodeString',Copy(U,1,127),Copy(U2,1,127));
end;


Function TestCodePages : TTestString;

var
  S1253 : TString1253;
  S1251 : TString1251;
  S866 : TString866;
  S850 : TString850;
  S8 : UTF8String;
  S : AnsiString;
  U : UnicodeString;
  Chars : array[0..7] of UnicodeChar;
  I : Integer;

begin
  Result:='';
  U:=Euro;
  S1253:=U;
  if not CheckBytes('Euro sign in code page 1253',#$80,S1253) then exit;
  S8:=S1253;
  if not CheckBytes('Code page 1253 to UTF-8',#$E2#$82#$AC,S8) then exit;
  S1251:=S1253;
  if not CheckBytes('Code page 1253 to 1251',#$88,S1251) then exit;
  U:=S1253;
  if not CheckUnits('Code page 1253 to UnicodeString',Euro,U) then exit;
  U:=#$0141#$00F3#$0064#$017A;
  S8:=U;
  if not CheckBytes('UnicodeString to UTF-8',#$C5#$81#$C3#$B3#$64#$C5#$BA,S8) then exit;
  if not CheckCodePage('Code page of a UTF-8 string',CP_UTF8,S8) then exit;
  S866:=S8;
  if not CheckCodePage('Code page after conversion to 866',866,S866) then exit;
  S:=S866;
  if not CheckCodePage('Code page after conversion to AnsiString',DefaultSystemCodePage,S) then exit;
  U:=#$043F#$0440#$0438;
  S866:=U;
  if not CheckBytes('Cyrillic text in code page 866',#$AF#$E0#$A8,S866) then exit;
  U:=S866;
  if not CheckUnits('Code page 866 to UnicodeString',#$043F#$0440#$0438,U) then exit;
  U:='abc'#$00A9#$00AE'123';
  S866:=U;
  S:=Copy(S866,1,4);
  if not CheckCodePage('Code page of a copied part',DefaultSystemCodePage,S) then exit;
  S850:=U;
  if not CheckBytes('UnicodeString to code page 850','abc'#$B8#$A9'123',S850) then exit;
  Chars:=S850;
  for I:=0 to 7 do
    if not AssertEquals('Code page 850 to array, character '+IntToStr(I),Ord(U[I+1]),Ord(Chars[I])) then exit;
end;


Function TestCompareCodePages : TTestString;

var
  S1253 : TString1253;
  S1251 : TString1251;
  U : UnicodeString;

begin
  Result:='';
  U:=Euro;
  S1253:=U;
  S1251:=U;
  if not AssertTrue('Same character has a different code',S1253[1]<>S1251[1]) then exit;
  if not AssertTrue('Same text is equal',S1253=S1251) then exit;
  if not AssertFalse('Same text is not different',S1253<>S1251) then exit;
  if not AssertFalse('Same text is not greater',S1253>S1251) then exit;
  if not AssertFalse('Same text is not smaller',S1253<S1251) then exit;
  S1253:=S1253+'a';
  if not AssertTrue('Longer text is greater',S1253>S1251) then exit;
  AssertTrue('Shorter text is smaller',S1251<S1253);
end;


// Returns the code page of an argument
Function ArgumentCodePage(Const S : RawByteString) : Integer;

begin
  Result:=StringCodePage(S);
end;


Function TestRawByteArgument : TTestString;

const
  Chars : array[0..4] of AnsiChar = 'test'#0;

var
  S866 : TString866;
  SS : ShortString;
  C : AnsiChar;
  W : WideChar;

begin
  Result:='';
  S866:='test';
  SS:='test';
  C:='t';
  W:='t';
  if not AssertEquals('String with a code page',866,ArgumentCodePage(S866)) then exit;
  if not AssertEquals('ShortString',Integer(DefaultSystemCodePage),ArgumentCodePage(SS)) then exit;
  if not AssertEquals('AnsiChar',Integer(DefaultSystemCodePage),ArgumentCodePage(C)) then exit;
  if not AssertEquals('WideChar',Integer(DefaultSystemCodePage),ArgumentCodePage(W)) then exit;
  if not AssertEquals('Character array',Integer(DefaultSystemCodePage),ArgumentCodePage(Chars)) then exit;
  AssertEquals('PAnsiChar',Integer(DefaultSystemCodePage),ArgumentCodePage(PAnsiChar(@Chars[0])));
end;


Function TestUnconverted : TTestString;

const
  Bytes = #128#156#196#200#250;

var
  SS : ShortString;
  P : PAnsiChar;
  S : AnsiString;
  S866 : TString866;
  S1252 : TString1252;

begin
  Result:='';
  SS:=Bytes;
  S866:=SS;
  if not CheckBytes('ShortString to code page 866',Bytes,S866) then exit;
  if not CheckCodePage('Code page of ShortString to 866',866,S866) then exit;
  S1252:=SS;
  if not CheckBytes('ShortString to code page 1252',Bytes,S1252) then exit;
  if not CheckCodePage('Code page of ShortString to 1252',1252,S1252) then exit;
  SS:='';
  SS:=S866;
  if not AssertEquals('Length of code page 866 to ShortString',5,Length(SS)) then exit;
  if not AssertEquals('Code page 866 to ShortString',0,CompareByte(SS[1],S866[1],5)) then exit;
  P:=Bytes;
  S:=P;
  if not CheckBytes('PAnsiChar to AnsiString',Bytes,S) then exit;
  if not CheckCodePage('Code page of PAnsiChar to AnsiString',DefaultSystemCodePage,S) then exit;
  S866:=P;
  if not CheckBytes('PAnsiChar to code page 866',Bytes,S866) then exit;
  CheckCodePage('Code page of PAnsiChar to 866',866,S866);
end;


Function TestUnicodeCase : TTestString;

var
  I : Integer;
  W : WideString;
  N : TTestString;

begin
  Result:='';
  for I:=Low(CasePairs) to High(CasePairs) do
    begin
    N:=' of text '+IntToStr(I);
    if not CheckUnits('UnicodeString upper case'+N,CasePairs[I].Upper,UnicodeUpperCase(CasePairs[I].Lower)) then exit;
    if not CheckUnits('UnicodeString lower case'+N,CasePairs[I].Lower,UnicodeLowerCase(CasePairs[I].Upper)) then exit;
    W:=CasePairs[I].Lower;
    if not CheckUnits('WideString upper case'+N,CasePairs[I].Upper,WideUpperCase(W)) then exit;
    W:=CasePairs[I].Upper;
    if not CheckUnits('WideString lower case'+N,CasePairs[I].Lower,WideLowerCase(W)) then exit;
    end;
end;


// Checks both case conversions of an AnsiString
Function CheckAnsiCase(Const Msg : TTestString; Const Lower, Upper : AnsiString) : Boolean;

begin
  Result:=CheckBytes(Msg+', upper case',Upper,widestringmanager.UpperAnsiStringProc(Lower))
    and CheckBytes(Msg+', lower case',Lower,widestringmanager.LowerAnsiStringProc(Upper));
end;


Function TestAnsiCase1252 : TTestString;

const
  Mixed = 'aBc'#$C4#$F6#$DC'1x'#$C9;
  Lower = 'abc'#$E4#$F6#$FC'1x'#$E9;
  Upper = 'ABC'#$C4#$D6#$DC'1X'#$C9;

var
  LongLower,LongUpper : AnsiString;
  I : Integer;

begin
  Result:='';
  DefaultSystemCodePage:=1252;
  if not CheckBytes('Mixed text, upper case',Upper,widestringmanager.UpperAnsiStringProc(Mixed)) then exit;
  if not CheckBytes('Mixed text, lower case',Lower,widestringmanager.LowerAnsiStringProc(Mixed)) then exit;
  if not CheckAnsiCase('Text',Lower,Upper) then exit;
  if not CheckAnsiCase('One character',#$E4,#$C4) then exit;
  if not CheckAnsiCase('Text with a null character','a'#0'b','A'#0'B') then exit;
  LongLower:='';
  LongUpper:='';
  for I:=1 to 100 do
    begin
    LongLower:=LongLower+Lower;
    LongUpper:=LongUpper+Upper;
    end;
  CheckAnsiCase('Long text',LongLower,LongUpper);
end;


Function TestAnsiCaseUTF8 : TTestString;

const
  Lower = #$C3#$A4#$C3#$B6#$C3#$BC;
  Upper = #$C3#$84#$C3#$96#$C3#$9C;

var
  S : AnsiString;

begin
  Result:='';
  DefaultSystemCodePage:=CP_UTF8;
  if not CheckAnsiCase('One character','a','A') then exit;
  if not CheckAnsiCase('ASCII text','abcixx','ABCIXX') then exit;
  if not CheckAnsiCase('Umlauts',Lower,Upper) then exit;
  // The lower case of a capital I with a dot is longer than the original
  S:=widestringmanager.LowerAnsiStringProc('ABC'#$C4#$B0'XX');
  if not AssertEquals('No null character in a longer result',0,Pos(AnsiChar(#0),S)) then exit;
  if not CheckBytes('Start of a longer result','abc',Copy(S,1,3)) then exit;
  CheckBytes('End of a longer result','xx',Copy(S,Length(S)-1,2));
end;


Function TestUnicodeCompare : TTestString;

var
  U1,U2 : UnicodeString;

begin
  Result:='';
  U1:='a'#$00E9'cde';
  U2:=U1;
  UniqueString(U2);
  if not AssertTrue('Equal strings',U1=U2) then exit;
  U1[2]:='f';
  if not AssertFalse('Other letter',U1=U2) then exit;
  if not AssertFalse('Other letter, WideSameStr',WideSameStr(U1,U2)) then exit;
  if not AssertTrue('Other letter, WideCompareText',WideCompareText(U1,U2)>0) then exit;
  if not AssertTrue('Other letter, WideCompareStr',WideCompareStr(U1,U2)>0) then exit;
  if not AssertTrue('Other letter, WideCompareStr reversed',WideCompareStr(U2,U1)<0) then exit;
  U1[2]:=#0;
  U2[2]:=#0;
  if not AssertTrue('Null character',U1=U2) then exit;
  if not AssertTrue('Null character, WideSameStr',WideSameStr(U1,U2)) then exit;
  if not AssertTrue('Null character, WideCompareStr',WideCompareStr(U1,U2)=0) then exit;
  if not AssertTrue('Null character, WideCompareText',WideCompareText(U1,U2)=0) then exit;
  U1[3]:='m';
  if not AssertFalse('Other letter after a null character, WideSameStr',WideSameStr(U1,U2)) then exit;
  if not AssertTrue('Other letter after a null character, WideCompareText',WideCompareText(U1,U2)>0) then exit;
  if not AssertTrue('Other letter after a null character, WideCompareStr',WideCompareStr(U1,U2)>0) then exit;
  AssertTrue('Other letter after a null character, WideCompareStr reversed',WideCompareStr(U2,U1)<0);
end;


Function TestCompareOptions : TTestString;

var
  I,U,W : Integer;
  W1,W2 : WideString;
  N : TTestString;

begin
  Result:='';
  if not AssertTrue('There is an active collation',GetActiveCollation<>Nil) then exit;
  for I:=Low(OptionChecks) to High(OptionChecks) do
    With OptionChecks[I] do
      begin
      N:='Comparison '+IntToStr(I)+' of "'+UnitsText(Left)+'" and "'+UnitsText(Right)+'"';
      W1:=Left;
      W2:=Right;
      U:=Sign(widestringmanager.CompareUnicodeStringProc(Left,Right,Options));
      W:=Sign(widestringmanager.CompareWideStringProc(W1,W2,Options));
      if Expected=NotEqual then
        begin
        if not AssertTrue(N,U<>0) then exit;
        end
      else if not AssertEquals(N,Expected,U) then exit;
      if not AssertEquals(N+' as WideString',U,W) then exit;
      end;
end;


// Converts a line of code points in hexadecimal notation to a string, text after ; or # is skipped
Function ParseCodePoints(Const Line : ShortString) : UnicodeString;

var
  I,Digit,Len : Integer;
  Code : Cardinal;
  HasCode : Boolean;
  High,Low : UnicodeChar;
  C : AnsiChar;

begin
  SetLength(Result,Length(Line));
  Len:=0;
  Code:=0;
  HasCode:=False;
  for I:=1 to Length(Line)+1 do
    begin
    if I<=Length(Line) then
      C:=Line[I]
    else
      C:=' ';
    case C of
      '0'..'9' : Digit:=Ord(C)-Ord('0');
      'A'..'F' : Digit:=Ord(C)-Ord('A')+10;
    else
      Digit:=-1;
    end;
    if Digit>=0 then
      begin
      Code:=Code*16+Cardinal(Digit);
      HasCode:=True;
      Continue;
      end;
    if HasCode then
      begin
      Inc(Len);
      if Code<=$FFFF then
        Result[Len]:=UnicodeChar(Code)
      else
        begin
        FromUCS4(Code,High,Low);
        Result[Len]:=High;
        Inc(Len);
        Result[Len]:=Low;
        end;
      Code:=0;
      HasCode:=False;
      end;
    if C in [';','#'] then
      Break;
    end;
  SetLength(Result,Len);
end;


// Checks that the lines of a file are in ascending order for collation aCollation
Function CheckOrder(Const FileName : String; aCollation : PUCA_DataBook) : Boolean;

var
  F : Text;
  Buffer : array[0..16383] of Byte;
  Line : ShortString;
  Prev,Cur : UnicodeString;
  PrevKey,CurKey : TUCASortKey;
  LineNr,Count : Longint;
  Place : TTestString;

begin
  Result:=False;
  LineNr:=0;
  Count:=0;
  Prev:='';
  PrevKey:=Nil;
  Assign(F,FileName);
  Reset(F);
  SetTextBuf(F,Buffer,SizeOf(Buffer));
  try
    while not EOF(F) do
      begin
      ReadLn(F,Line);
      Inc(LineNr);
      Cur:=ParseCodePoints(Line);
      if Cur='' then
        Continue;
      CurKey:=ComputeSortKey(Cur,aCollation);
      if Count>0 then
        if (CompareSortKey(CurKey,PrevKey)<0) or (IncrementalCompareString(Cur,Prev,aCollation)<0)
           or (UnicodeCompareStr(Cur,Prev)<0) then
          begin
          Place:='Line '+IntToStr(LineNr)+': '+UnitsText(Cur)+'is not before '+UnitsText(Prev);
          if not AssertTrue(Place+', sort key',CompareSortKey(CurKey,PrevKey)>=0) then exit;
          if not AssertTrue(Place+', incremental comparison',IncrementalCompareString(Cur,Prev,aCollation)>=0) then exit;
          if not AssertTrue(Place+', widestring manager',UnicodeCompareStr(Cur,Prev)>=0) then exit;
          end;
      Inc(Count);
      Prev:=Cur;
      PrevKey:=CurKey;
      end;
  finally
    Close(F);
  end;
  Result:=AssertTrue('Number of lines with code points: '+IntToStr(Count),Count>200000);
end;


// Checks the DUCET collation with a test file and the given treatment of variable characters
Procedure CheckCollation(Const FileName : String; Weight : TUCA_VariableKind);

var
  Collation : PUCA_DataBook;
  OldWeight : TUCA_VariableKind;
  Path : String;

begin
  Path:=ExtractFilePath(ParamStr(0))+FileName;
  if not FileExists(Path) then
    Path:=FileName;
  if not FileExists(Path) then
    begin
    Ignore('File '+FileName+' not found');
    exit;
    end;
  Collation:=FindCollation('DUCET');
  if not AssertTrue('Collation DUCET exists',Collation<>Nil) then exit;
  OldWeight:=Collation^.VariableWeight;
  try
    Collation^.VariableWeight:=Weight;
    if not AssertTrue('Activate collation DUCET',SetActiveCollation(Collation)) then exit;
    CheckOrder(Path,Collation);
  finally
    Collation^.VariableWeight:=OldWeight;
    SetActiveCollation(Collation);
  end;
end;


Function TestCollationNonIgnorable : TTestString;

begin
  Result:='';
  CheckCollation('CollationTest_NON_IGNORABLE_SHORT.txt',TUCA_VariableKind.ucaNonIgnorable);
end;


Function TestCollationShifted : TTestString;

begin
  Result:='';
  CheckCollation('CollationTest_SHIFTED_SHORT.txt',TUCA_VariableKind.ucaShifted);
end;


var
  Suite : PSuite;

initialization
  Suite:=EnsureSuite('FPWideString');
  AddTest('AnsiUnicode',@TestAnsiUnicode,Suite);
  AddTest('CodePages',@TestCodePages,Suite);
  AddTest('CompareCodePages',@TestCompareCodePages,Suite);
  AddTest('RawByteArgument',@TestRawByteArgument,Suite);
  AddTest('Unconverted',@TestUnconverted,Suite);
  AddTest('UnicodeCase',@TestUnicodeCase,Suite);
  AddTest('AnsiCase1252',@TestAnsiCase1252,Suite);
  AddTest('AnsiCaseUTF8',@TestAnsiCaseUTF8,Suite);
  AddTest('UnicodeCompare',@TestUnicodeCompare,Suite);
  AddTest('CompareOptions',@TestCompareOptions,Suite);
  AddTest('CollationNonIgnorable',@TestCollationNonIgnorable,Suite);
  AddTest('CollationShifted',@TestCollationShifted,Suite);
end.
