{ %target=linux,darwin }

{ code page 65000 is UTF-7 for cwstring and for TEncoding.UTF7 }
program tcwstrutf7;

{$mode objfpc}{$H+}

uses
  cwstring, SysUtils;

{ asks whether this system's iconv has UTF-7 }
{$ifdef darwin}
{$linklib iconv}
function iconv_open(tocode, fromcode: PAnsiChar): pointer; cdecl; external 'iconv' name 'iconv_open';
{$else}
{$linklib c}
function iconv_open(tocode, fromcode: PAnsiChar): pointer; cdecl; external 'c' name 'iconv_open';
{$endif}

var
  Failed: boolean;

procedure Check(const u: unicodestring; const Expected: ansistring);
var
  s: RawByteString;
  back: unicodestring;
  b: TBytes;
  viaencoding: ansistring;
  i: longint;
begin
  widestringmanager.Unicode2AnsiMoveProc(PUnicodeChar(u),s,CP_UTF7,length(u));
  widestringmanager.Ansi2UnicodeMoveProc(PAnsiChar(s),CP_UTF7,back,length(s));
  SetCodePage(s,CP_ACP,false);
  b:=TEncoding.UTF7.GetBytes(u);
  viaencoding:='';
  for i:=0 to high(b) do
    viaencoding:=viaencoding+chr(b[i]);
  if (s<>Expected) or (viaencoding<>Expected) or
     (back<>u) or (TEncoding.UTF7.GetString(b)<>u) then
    begin
      writeln('got ',s,' and ',viaencoding,', expected ',Expected,', back ',back=u,' and ',TEncoding.UTF7.GetString(b)=u);
      Failed:=true;
    end;
end;

{ reads UTF-7 text written by someone else }
procedure CheckRead(const s: ansistring; const Expected: unicodestring);
var
  back, viabuffer: unicodestring;
  b: TBytes;
  i: longint;
begin
  widestringmanager.Ansi2UnicodeMoveProc(PAnsiChar(s),CP_UTF7,back,length(s));
  SetLength(b,length(s));
  for i:=1 to length(s) do
    b[i-1]:=ord(s[i]);
  SetLength(viabuffer,length(s));
  SetLength(viabuffer,UnicodeFromLocaleChars(CP_UTF7,0,PAnsiChar(s),length(s),PWideChar(viabuffer),length(viabuffer)));
  if (back<>Expected) or (TEncoding.UTF7.GetString(b)<>Expected) or (viabuffer<>Expected) then
    begin
      write('reading ',s,': got');
      for i:=1 to length(back) do
        write(' ',hexstr(ord(back[i]),4));
      writeln(', expected ',length(Expected),' characters; through TEncoding ',TEncoding.UTF7.GetString(b)=Expected,
        ', into a buffer ',viabuffer=Expected);
      Failed:=true;
    end;
end;

begin
  if iconv_open('UTF-7','UTF-8')=pointer(ptrint(-1)) then
    begin
      writeln('no converter to UTF-7 here');
      halt(0);
    end;
  Check('abc','abc');
  Check('a+b','a+-b');
  Check('A'#$E9'B','A+AOk-B');
  { a string that ends in the encoded part }
  Check('A'#$E9,'A+AOk-');
  Check(#$E9,'+AOk-');
  Check(#$65E5#$672C,'+ZeVnLA-');
  CheckRead('+AIA-',#$80);
  CheckRead('+AIA',#$80);
  CheckRead('+AIA-+AOk-',#$80#$E9);
  CheckRead('+AIA--',#$80'-');
  CheckRead('a+-','a+');
  CheckRead('abc-','abc-');
  if Failed then
    halt(1);
  writeln('ok');
end.
