{$mode delphiunicode}
{ a WideChar is in a set of AnsiChar if the set has an element with the same
  ordinal value, like in Delphi. It may not be replaced by a similar character
  that is in the code page }
program tset24;

type
  TCharSet = set of AnsiChar;

var
  s: TCharSet;
  first: AnsiChar;

function isword(c: WideChar): boolean;
begin
  result:=c in ['a'..'z','0'..'9'];
end;

function isdash(c: WideChar): boolean;
begin
  result:=c in ['-'];
end;

function isquestion(c: WideChar): boolean;
begin
  result:=c in ['?'];
end;

function isinvar(c: WideChar): boolean;
begin
  result:=c in s;
end;

function isfrom(c: WideChar): boolean;
begin
  result:=c in [first..'z'];
end;

var
  i: longint;
  c: WideChar;
begin
  s:=['k',#$80,#$E9];
  first:='d';
  for i:=0 to $ffff do
    begin
      c:=WideChar(i);
      if isword(c)<>(((i>=ord('a')) and (i<=ord('z'))) or ((i>=ord('0')) and (i<=ord('9')))) then
        halt(1);
      if isdash(c)<>(i=ord('-')) then
        halt(2);
      if isinvar(c)<>((i=ord('k')) or (i=$80) or (i=$E9)) then
        halt(3);
      if isfrom(c)<>((i>=ord('d')) and (i<=ord('z'))) then
        halt(4);
      if isquestion(c)<>(i=ord('?')) then
        halt(5);
    end;
end.
