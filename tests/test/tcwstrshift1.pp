{ %target=linux,darwin }

{ a string converted to a stateful encoding through cwstring ends in the
  encoding's initial state: the sequence that returns to it is part of the
  string, and the next string does not start with it. In ISO-2022-JP (code page
  50220) ESC $ B selects JIS X 0208 and ESC ( B returns to ASCII; in
  ISO-2022-KR (50225), after a header, SO selects KS C 5601 and SI returns }
program tcwstrshift1;

{$mode objfpc}{$H+}

uses
  cwstring;

var
  Messages: array[1..20] of ansistring;
  Failed: longint;

procedure Check(const u: unicodestring; cp: TSystemCodePage; const Expected: ansistring; const Name: ansistring);
var
  s: RawByteString;
  hex: ansistring;
  i: longint;
begin
  widestringmanager.Unicode2AnsiMoveProc(PUnicodeChar(u),s,cp,length(u));
  hex:='';
  for i:=1 to length(s) do
    hex:=hex+HexStr(ord(s[i]),2);
  { written at the end, in the original code page }
  if hex<>Expected then
    begin
      inc(Failed);
      Messages[Failed]:=Name+': '+hex+', expected '+Expected;
    end;
end;

const
  Kanji: unicodestring = #$65E5;
  Hangul: unicodestring = #$D55C;

{ whether cwstring has a converter to cp, which writes an escape sequence first }
function HasConverter(cp: TSystemCodePage; const u: unicodestring): boolean;
var
  s: RawByteString;
begin
  widestringmanager.Unicode2AnsiMoveProc(PUnicodeChar(u),s,cp,length(u));
  result:=(s<>'') and (s[1]=#$1B);
  if not result then
    writeln('no converter to code page ',cp,' here');
end;

{ a long text converted to ISO-2022-JP: the result must convert back to the
  text, start with ESC $ B and end with ESC ( B, the initial state. How often
  the escape sequences repeat in between is the converter's choice: glibc
  writes one pair, musl one pair for each character, so that the room made for
  the result is enlarged on the way }
procedure CheckLong(const u: unicodestring; cp: TSystemCodePage; const Name: ansistring);
var
  s: RawByteString;
  back: unicodestring;
  slen, backlen: shortstring;
  n: longint;
begin
  widestringmanager.Unicode2AnsiMoveProc(PUnicodeChar(u),s,cp,length(u));
  widestringmanager.Ansi2UnicodeMoveProc(PAnsiChar(s),cp,back,length(s));
  { byte by byte: s has code page cp, so comparing it with a string would
    convert it first }
  n:=length(s);
  if (back<>u) or (n<6) or
     (s[1]<>#$1B) or (s[2]<>'$') or (s[3]<>'B') or
     (s[n-2]<>#$1B) or (s[n-1]<>'(') or (s[n]<>'B') then
    begin
      str(length(s),slen);
      str(length(back),backlen);
      inc(Failed);
      Messages[Failed]:=Name+': '+slen+' bytes, '+backlen+' characters back';
    end;
end;

var
  OldCP: TSystemCodePage;
  LongText: unicodestring;
  i: longint;
begin
  OldCP:=DefaultSystemCodePage;
  if HasConverter(50220,Kanji) then
    begin
      Check(Kanji,50220,'1B2442467C1B2842','kanji');
      Check('A'+Kanji,50220,'411B2442467C1B2842','letter and kanji');
      Check(Kanji+'A',50220,'1B2442467C1B284241','kanji and letter');
      Check('AB',50220,'4142','letters');
      LongText:='';
      for i:=1 to 300 do
        LongText:=LongText+Kanji;
      CheckLong(LongText,50220,'300 kanji');
{$ifndef darwin}
      { half of a surrogate pair becomes a question mark, also when the room
        made for the result is used up (9 bytes for the last string); macOS'
        iconv loses the state it was in when it meets one }
      Check(Kanji+#$DC00+'A',50220,'1B2442467C1B28423F41','half a pair inside');
      Check(Kanji+#$D800,50220,'1B2442467C1B28423F','half a pair at the end');
      Check(Kanji+'A'+#$DC00,50220,'1B2442467C1B2842413F','half a pair, no room left');
{$endif darwin}
      { the converter of the default code page is used again for each string }
      SetMultiByteConversionCodePage(50220);
      Check(Kanji,50220,'1B2442467C1B2842','default code page, kanji');
      Check('AB',50220,'4142','default code page, letters after it');
      Check(Kanji,50220,'1B2442467C1B2842','default code page, kanji again');
      SetMultiByteConversionCodePage(OldCP);
    end;
  if HasConverter(50225,Hangul) then
    begin
      Check('',50225,'','empty string');
      Check(Hangul,50225,'1B2429430E47510F','hangul');
      SetMultiByteConversionCodePage(50225);
      Check(Hangul,50225,'1B2429430E47510F','default code page, hangul');
{$ifndef darwin}
      { macOS' iconv writes the header of ISO-2022-KR once for each converter }
      Check(Hangul,50225,'1B2429430E47510F','default code page, hangul again');
{$endif darwin}
      SetMultiByteConversionCodePage(OldCP);
    end;
  for i:=1 to Failed do
    writeln(Messages[i]);
  if Failed<>0 then
    halt(1);
  writeln('ok');
end.
