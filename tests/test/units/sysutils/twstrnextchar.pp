{ StrNextChar, AnsiStrScan and AnsiStrRScan with a PWideChar }
{$mode objfpc}
uses
  SysUtils;

var
  Failed: Boolean = False;

procedure Check(const Name: ShortString; Got, Expected: SizeInt);
begin
  if Got = Expected then
    Exit;
  WriteLn(Name, ': ', Got, ' instead of ', Expected);
  Failed := True;
end;

procedure CheckNext(const Name: ShortString; const Text: array of Word; Expected: SizeInt);
var
  P: PWideChar;
begin
  P := PWideChar(@Text[0]);
  Check(Name, StrNextChar(P) - P, Expected);
end;

const
  Text: array[0..6] of WideChar = ('a', 'b', 'c', 'a', 'b', 'c', #0);

var
  P: PWideChar;
begin
  CheckNext('letter', [Ord('a'), Ord('b'), 0], 1);
  CheckNext('end', [0, Ord('b'), 0], 0);
  CheckNext('surrogate pair', [$D83D, $DE00, Ord('x'), 0], 2);
  CheckNext('first half and a letter', [$D83D, Ord('a'), Ord('x'), 0], 1);
  CheckNext('first half at the end', [$D83D, 0, Ord('x'), 0], 1);
  CheckNext('last pair', [$DBFF, $DFFF, Ord('x'), 0], 2);
  CheckNext('no pair, below', [$D7FF, $DC00, 0], 1);
  CheckNext('no pair, above', [$D800, $E000, 0], 1);
  CheckNext('second half', [$DE00, Ord('a'), Ord('x'), 0], 1);
  P := PWideChar(@Text[0]);
  Check('scan', AnsiStrScan(P, WideChar('c')) - P, 2);
  Check('scan for the end', AnsiStrScan(P, WideChar(#0)) - P, 6);
  Check('scan, not there', Ord(AnsiStrScan(P, WideChar('x')) = nil), 1);
  Check('scan back', AnsiStrRScan(P, WideChar('c')) - P, 5);
  Check('nil', Ord(StrNextChar(PWideChar(nil)) = nil), 1);
  if Failed then
    Halt(1);
  WriteLn('ok');
end.
