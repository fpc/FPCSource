{ SearchBuf without soDown searches from the start of the selection to the start
  of the buffer: the selected text itself is not found again }
{$mode objfpc}{$H+}
uses
  StrUtils;

const
  Text: AnsiString = 'one two one';

var
  Failed: Boolean = False;

procedure Check(SelStart, SelLength: SizeInt; Options: TStringSearchOptions; Expected: SizeInt);
var
  P: PAnsiChar;
  Got: SizeInt;
begin
  P := SearchBuf(PAnsiChar(Text), Length(Text), SelStart, SelLength, 'one', Options);
  Got := -1;
  if P <> nil then
    Got := P - PAnsiChar(Text);
  if Got = Expected then
    Exit;
  WriteLn('from ', SelStart, ', ', SelLength, ' selected: ', Got, ' instead of ', Expected);
  Failed := True;
end;

begin
  { up }
  Check(11, 0, [], 8);
  Check(8, 3, [], 0);
  Check(8, 0, [], 0);
  Check(0, 3, [], -1);
  Check(12, 0, [], 8);
  Check(8, 9, [], 0);
  Check(-1, 0, [], -1);
  Check(8, 3, [soMatchCase, soWholeWord], 0);
  { down }
  Check(0, 0, [soDown], 0);
  Check(0, 3, [soDown], 8);
  Check(8, 3, [soDown], -1);
  Check(12, 0, [soDown], -1);
  { nothing behind the buffer is read }
  if (SearchBuf(PAnsiChar(Text), 10, 10, 0, 'e', [soWholeWord]) <> nil) or (SearchBuf(nil, 0, 0, 0, 'e', []) <> nil) or
     (SearchBuf(nil, 0, 0, 0, 'e', [soDown]) <> nil) or (SearchBuf(PAnsiChar(Text), 0, 3, 0, 'o', []) <> nil) then
  begin
    WriteLn('found behind the end');
    Failed := True;
  end;
  if Failed then
    Halt(1);
  WriteLn('ok');
end.
