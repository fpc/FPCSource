{ %norun }
{ %target=linux,darwin,freebsd }
{ %neededafter }

{ the library of tlib12b.pp }
library tlib12a;

{$mode objfpc}{$h+}

uses
  cwstring, clocale, sysutils;

function CodePage: longint;
begin
  Result:=DefaultSystemCodePage;
end;

{ upper case of a character, by its code in UTF-16 }
function UpperWide(c: longint): longint;
begin
  Result:=ord(WideUpperCase(widechar(c))[1]);
end;

{ upper case of a character with two bytes in UTF-8 }
function UpperAnsi(c: longint): longint;
var
  s: ansistring;
begin
  s:=ansichar(hi(word(c)))+ansichar(lo(word(c)));
  s:=AnsiUpperCase(s);
  Result:=-1;
  if length(s)=2 then
    Result:=ord(s[1]) shl 8 or ord(s[2]);
end;

{ dlsym puts the prefix of C in front of a name on Darwin }
exports
  CodePage {$ifdef darwin}name '_CodePage'{$endif},
  UpperWide {$ifdef darwin}name '_UpperWide'{$endif},
  UpperAnsi {$ifdef darwin}name '_UpperAnsi'{$endif};

end.
