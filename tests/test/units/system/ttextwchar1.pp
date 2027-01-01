{ Read(text, widechar) reads the characters of the code page of the file }

{$mode objfpc}{$H+}

{$ifdef unix}
uses
  cwstring;
{$endif}

const
  FileName = 'ttextwchar1.txt';

var
  Errors: Integer;

{ reads the characters that Want has, and then nothing else }
procedure Check(CodePage: TSystemCodePage; const Bytes: RawByteString; const Want: array of Word);
var
  Raw: file;
  T: Text;
  C: WideChar;
  I, E: Integer;
begin
  Assign(Raw, FileName);
  Rewrite(Raw, 1);
  BlockWrite(Raw, Bytes[1], Length(Bytes));
  Close(Raw);
  Assign(T, FileName);
  SetTextCodePage(T, CodePage);
  Reset(T);
  for I := 0 to High(Want) do
    begin
      C := #0;
      {$I-}
      Read(T, C);
      {$I+}
      E := IOResult;
      if (E <> 0) or (Ord(C) <> Want[I]) then
        begin
          WriteLn('code page ', CodePage, ', character ', I, ': ', HexStr(Ord(C), 4), ' error ', E);
          Inc(Errors);
        end;
    end;
  if not EoF(T) then
    begin
      WriteLn('code page ', CodePage, ': not at the end');
      Inc(Errors);
    end;
  Close(T);
  Erase(Raw);
end;

procedure CheckInvalid(const S: RawByteString);
var
  Raw: file;
  T: Text;
  C: WideChar;
begin
  Assign(Raw, FileName);
  Rewrite(Raw, 1);
  BlockWrite(Raw, S[1], Length(S));
  Close(Raw);
  Assign(T, FileName);
  SetTextCodePage(T, CP_UTF8);
  Reset(T);
  {$I-}
  Read(T, C);
  {$I+}
  if IOResult <> 106 then
    begin
      WriteLn('invalid UTF-8, first byte ', HexStr(Ord(S[1]), 2), ': no error');
      Inc(Errors);
    end;
  Close(T);
  Erase(Raw);
end;

begin
  Check(1252, 'gr'#$FC'n'#$80#10, [Ord('g'), Ord('r'), $FC, Ord('n'), $20AC, 10]);
  Check(CP_UTF8, 'gr'#$C3#$BC'n'#$E2#$82#$AC#10, [Ord('g'), Ord('r'), $FC, Ord('n'), $20AC, 10]);
  Check(1251, #$C4#$E0, [$414, $430]);
  { U+FFFD itself is valid }
  Check(CP_UTF8, #$EF#$BF#$BD, [$FFFD]);
  { the first byte of a character of two bytes, and then another character }
  CheckInvalid(#$C3'ab');
  { a byte that cannot be the first one }
  CheckInvalid(#$80'a');
  CheckInvalid(#$FF'a');
  { a surrogate, and a longer form of #0 }
  CheckInvalid(#$ED#$A0#$80);
  CheckInvalid(#$C0#$80);
  if Errors <> 0 then
    Halt(1);
  WriteLn('ok');
end.
