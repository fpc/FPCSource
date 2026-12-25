{ SearchBuf with a PWideChar }
{$mode objfpc}{$H+}
uses
  {$if defined(go32v2) or defined(wasi)}unicodeducet, fpwidestring, cpall,
  {$elseif defined(darwin)}iosxwstr,
  {$elseif defined(unix)}cwstring,{$endif}
  StrUtils;

var
  Failed: Boolean = False;

procedure Find(const Name: ShortString; const Text, Sub: UnicodeString; SelStart, SelLength: SizeInt;
  Options: TStringSearchOptions; Expected: SizeInt);
var
  P: PWideChar;
  Got: SizeInt;
begin
  P := SearchBuf(PWideChar(Text), Length(Text), SelStart, SelLength, Sub, Options);
  Got := -1;
  if P <> nil then
    Got := P - PWideChar(Text);
  if Got = Expected then
    Exit;
  WriteLn(Name, ': ', Got, ' instead of ', Expected);
  Failed := True;
end;

const
  Umlaut: UnicodeString = 'x'#$00E4'y '#$00C4;
  Cyrillic: UnicodeString = #$0436' '#$0416;

var
  Text: UnicodeString;
begin
  Find('down', 'one two one', 'one', 0, 0, [soDown], 0);
  Find('down again', 'one two one', 'one', 0, 3, [soDown], 8);
  Find('down, middle', 'one two one', 'one', 1, 0, [soDown], 8);
  Find('case off', 'one ONE', 'ONE', 0, 0, [soDown], 0);
  Find('case on', 'one ONE', 'ONE', 0, 0, [soDown, soMatchCase], 4);
  Find('case off, umlaut', Umlaut, WideChar($00C4), 0, 0, [soDown], 1);
  Find('case on, umlaut', Umlaut, WideChar($00C4), 0, 0, [soDown, soMatchCase], 4);
  Find('case off, cyrillic', Cyrillic, WideChar($0416), 0, 0, [soDown], 0);
  Find('word', 'onex one', 'one', 0, 0, [soDown, soWholeWord], 5);
  Find('word, umlaut beside', 'one'#$00E4' one', 'one', 0, 0, [soDown, soWholeWord], 5);
  Find('word, cyrillic beside', 'one'#$0436' one', 'one', 0, 0, [soDown, soWholeWord], 5);
  Find('word, dash beside', 'one'#$2013'one', 'one', 0, 0, [soDown, soWholeWord], 0);
  Find('word, surrogates beside', 'one'#$D83D#$DE00, 'one', 0, 0, [soDown, soWholeWord], 0);
  Find('word, letter without case beside', 'one'#$05D0' one', 'one', 0, 0, [soDown, soWholeWord], 5);
  Find('up', 'one two one', 'one', 11, 0, [], 8);
  Find('up from the second', 'one two one', 'one', 8, 3, [], 0);
  Find('up from the second, start', 'one two one', 'one', 8, 0, [], 0);
  Find('up, middle', 'one two one', 'one', 5, 0, [], 0);
  Find('up, inside a match', 'one two one', 'one', 9, 0, [], 0);
  Find('up, start', 'one two one', 'one', 0, 0, [], -1);
  Find('up, behind the end', 'one two one', 'one', 12, 0, [], 8);
  Find('up, word', 'one xone', 'one', 8, 0, [soWholeWord], 0);
  Find('start behind the end', 'one', 'one', 4, 0, [soDown], -1);
  Find('negative start', 'one', 'one', -1, 0, [soDown], -1);
  Find('empty', 'one', '', 0, 0, [soDown], -1);
  Find('longer than the buffer', 'one', 'onetwo', 0, 0, [soDown], -1);
  Find('a part at the end', 'two on', 'one', 0, 0, [soDown], -1);
  { without options: down, case off }
  Text := 'two ONE';
  if SearchBuf(PWideChar(Text), Length(Text), 0, 0, 'one') <> PWideChar(Text) + 4 then
  begin
    WriteLn('without options');
    Failed := True;
  end;
  { nothing behind the buffer is found }
  if (SearchBuf(PWideChar(Text), 6, 0, 0, 'one', [soDown]) <> nil) or (SearchBuf(PWideChar(nil), 0, 0, 0, 'e', []) <> nil) or
     (SearchBuf(PWideChar(nil), 0, 0, 0, 'e', [soDown]) <> nil) then
  begin
    WriteLn('found behind the end');
    Failed := True;
  end;
  if Failed then
    Halt(1);
  WriteLn('ok');
end.
