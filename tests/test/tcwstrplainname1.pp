{ %target=linux,darwin }

{ cwstring converts to a code page that is not the system's also where the C
  library's iconv refuses a name with the //TRANSLIT suffix (musl) }
program tcwstrplainname1;

{$mode objfpc}{$H+}

uses
  cwstring;

type
  tpage1252 = type ansistring(1252);
  tpage1251 = type ansistring(1251);

var
  u: unicodestring;
  p: tpage1252;
  q: tpage1251;
  r: rawbytestring;
  a: ansistring;
  oldcp: TSystemCodePage;
  failed: boolean;

procedure check(const name: ansistring; const s: rawbytestring; cp: TSystemCodePage; b: byte);
  begin
    if (stringcodepage(s)<>cp) or (length(s)<>1) or (ord(s[1])<>b) then
      begin
        writeln('wrong: ',name,': page ',stringcodepage(s),', length ',length(s));
        failed:=true;
      end;
  end;

begin
  failed:=false;
  { the conversions to 1252 and 1251 below are to a page that is not the system's, whatever the locale's is }
  oldcp:=DefaultSystemCodePage;
  DefaultSystemCodePage:=CP_UTF8;
  u:=widechar($00e9);
  p:=tpage1252(u);
  check('U+00E9 to code page 1252',p,1252,$e9);
  u:=widechar($0416);
  q:=tpage1251(u);
  check('U+0416 to code page 1251',q,1251,$c6);
  { $80 is the euro sign in 1252; a conversion without a converter would give U+0080 }
  r:=#$80;
  setcodepage(r,1252,false);
  u:=unicodestring(r);
  if (length(u)<>1) or (u[1]<>widechar($20ac)) then
    begin
      writeln('wrong: code page 1252 to UTF-16');
      failed:=true;
    end;
  { the system code page's converter is opened again when the page changes }
  DefaultSystemCodePage:=1251;
  u:=widechar($0416);
  a:=u;
  check('U+0416 to the system code page 1251',a,1251,$c6);
  DefaultSystemCodePage:=oldcp;
  if failed then
    halt(1);
  writeln('ok');
end.
