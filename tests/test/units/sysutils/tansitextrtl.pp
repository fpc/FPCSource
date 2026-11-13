{ AnsiUpperCase, AnsiLowerCase, AnsiCompareStr, AnsiCompareText, AnsiSameStr and AnsiSameText case and compare
  ASCII text in both RTL flavours. In a Unicode RTL (the unicodertl subtarget) they work on the UnicodeString they
  are given, so a letter the conversion code page cannot hold is still cased and told apart from other letters. }
program tansitextrtl;

{$mode delphiunicode}

uses
  {$ifdef unix}{$ifdef darwin}iosxwstr{$else}cwstring{$endif},{$endif}
  SysUtils;

var
  ErrCount: Integer = 0;

procedure Check(const aName: UnicodeString; aOk: Boolean);
begin
  if not aOk then
    begin
      WriteLn('FAIL ', aName);
      Inc(ErrCount);
    end;
end;

{$ifdef linux}
function setlocale(aCategory: LongInt; aLocale: PAnsiChar): PAnsiChar; cdecl; external 'c' name 'setlocale';
{$endif}

{$ifdef FPC_SUBTARGET_UNICODERTL}
var
  SavedCodePage: TSystemCodePage;
  CyrLower, CyrUpper, GreekLower, GreekUpper, Katakana, Hiragana: string;
{$endif}

begin
{$ifdef linux}
  { towupper and towlower follow the locale, and the runner's may be C (LC_ALL is 6) }
  if setlocale(6, 'C.UTF-8') = nil then
    begin
      WriteLn('locale C.UTF-8 is not available');
      Halt(20);
    end;
{$endif}
  Check('plain upper', AnsiUpperCase('True') = 'TRUE');
  Check('plain lower', AnsiLowerCase('True') = 'true');
  Check('plain same text', AnsiSameText('TRUE', 'true'));
  Check('plain compare text', AnsiCompareText('TRUE', 'true') = 0);
  Check('plain not same str', not AnsiSameStr('TRUE', 'true'));
  Check('plain compare str', AnsiCompareStr('abc', 'abd') < 0);
{$ifdef FPC_SUBTARGET_UNICODERTL}
  { code page 1252 holds none of these letters, whatever the system's code page is }
  SavedCodePage := DefaultSystemCodePage;
  SetMultiByteConversionCodePage(1252);
  try
    CyrLower := WideChar($0436);
    CyrUpper := WideChar($0416);
    GreekLower := WideChar($03B4);
    GreekUpper := WideChar($0394);
    Katakana := WideChar($30AB);
    Hiragana := WideChar($304B);
    Check('upper cyrillic', AnsiUpperCase(CyrLower) = CyrUpper);
    Check('upper greek', AnsiUpperCase(GreekLower) = GreekUpper);
    Check('upper katakana', AnsiUpperCase(Katakana) = Katakana);
    Check('lower cyrillic', AnsiLowerCase(CyrUpper) = CyrLower);
    Check('lower greek', AnsiLowerCase(GreekUpper) = GreekLower);
    Check('lower katakana', AnsiLowerCase(Katakana) = Katakana);
    Check('same text cases', AnsiSameText(CyrLower, CyrUpper) and AnsiSameText(GreekLower, GreekUpper));
    Check('same text scripts', not AnsiSameText(CyrLower, GreekLower));
    Check('same text kana', not AnsiSameText(Katakana, Hiragana));
    Check('compare text scripts', (AnsiCompareText(CyrLower, GreekLower) <> 0) and (AnsiCompareText(Katakana, Hiragana) <> 0));
    Check('same str cases', not AnsiSameStr(CyrLower, CyrUpper) and not AnsiSameStr(GreekLower, GreekUpper));
    Check('same str scripts', not AnsiSameStr(CyrLower, GreekLower) and not AnsiSameStr(Katakana, Hiragana));
    Check('compare str scripts', (AnsiCompareStr(CyrLower, GreekLower) <> 0) and (AnsiCompareStr(Katakana, Hiragana) <> 0));
    Check('same str itself', AnsiSameStr(Katakana, Katakana) and (AnsiCompareStr(CyrLower, CyrLower) = 0));
  finally
    SetMultiByteConversionCodePage(SavedCodePage);
  end;
{$endif}
  if ErrCount <> 0 then
    Halt(1);
  WriteLn('ok');
end.
