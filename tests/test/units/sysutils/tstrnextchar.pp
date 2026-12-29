{ StrNextChar goes to the next character, not to the end of the text }
{$mode objfpc}{$H+}
uses
  {$ifdef unix}{$ifdef darwin}iosxwstr{$else}cwstring{$endif},{$endif}
  SysUtils;

var
  Failed: Boolean = False;

procedure Check(const Name: ShortString; const Text: RawByteString; Expected: SizeInt);
var
  Got: SizeInt;
begin
  Got := StrNextChar(PAnsiChar(Text)) - PAnsiChar(Text);
  if Got = Expected then
    Exit;
  WriteLn(Name, ': ', Got, ' instead of ', Expected);
  Failed := True;
end;

begin
  Check('letter', 'abc', 1);
  Check('end', '', 0);
  if StrNextChar(PAnsiChar(nil)) <> nil then
    Halt(2);
  { an empty text has no last character }
  if Assigned(AnsiLastChar(AnsiString(''))) or Assigned(AnsiLastChar(UnicodeString(''))) or
     Assigned(AnsiStrLastChar(nil)) or Assigned(AnsiStrLastChar(#0)) then
    Halt(3);
  if (AnsiLastChar(AnsiString('ab'))^ <> 'b') or (AnsiLastChar(UnicodeString('ab'))^ <> 'b') then
    Halt(4);
{$ifdef unix}
  if DefaultSystemCodePage = CP_UTF8 then
  begin
    Check('two bytes', #$C3#$A4'b', 2);
    Check('three bytes', #$E2#$82#$AC'b', 3);
    Check('four bytes', #$F0#$9F#$98#$80'b', 4);
    Check('invalid byte', #$A4'b', 1);
    Check('incomplete, end', #$C3, 1);
    Check('incomplete, letter', #$C3'b', 1);
  end;
{$endif}
  if Failed then
    Halt(1);
  WriteLn('ok');
end.
