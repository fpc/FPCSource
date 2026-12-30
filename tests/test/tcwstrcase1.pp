{ %target=linux,freebsd,darwin }

{ AnsiLowerCase and AnsiUpperCase of a text that needs more bytes in the other case than in its own }
program tcwstrcase1;

{$mode objfpc}{$h+}

uses
  cwstring, sysutils;

function Rep(const s: string; n: longint): string;
begin
  Result:='';
  while n>0 do
    begin
      Result:=Result+s;
      dec(n);
    end;
end;

procedure Check(const got, want: string);
begin
  if got<>want then
    begin
      writeln('wrong: ',length(got),' bytes for ',length(want));
      halt(1);
    end;
end;

const
  { U+023A has two bytes, its lower case U+2C65 three; U+0250 two, its upper case U+2C6F three }
  Upper = #$C8#$BA;
  Lower = #$E2#$B1#$A5;
  Turned = #$C9#$90;
  TurnedUpper = #$E2#$B1#$AF;
var
  i: longint;
begin
  DefaultSystemCodePage:=CP_UTF8;
  { the locale has to be a UTF-8 one }
  if (AnsiLowerCase(Upper)<>Lower) or (AnsiUpperCase(Turned)<>TurnedUpper) then
    begin
      writeln('not checked');
      halt(0);
    end;
  for i:=1 to 200 do
    begin
      Check(AnsiLowerCase(Rep(Upper,i)),Rep(Lower,i));
      Check(AnsiUpperCase(Rep(Turned,i)),Rep(TurnedUpper,i));
    end;
  writeln('ok');
end.
