{ %OPT=-O2 }
{ "if p^ <> v then p^ := v" must not store when p^ already holds v: p can
  point at read-only memory, as a typed constant under $J- does on targets
  that write-protect constant data }
program tcmpjemov1;

{$mode objfpc}
{$J-}

const
  ZeroByte: byte = 0;
  ZeroWord: word = 0;
  ZeroLongWord: longword = 0;

var
  SetByte: byte = 7;
  SetWord: word = 7;
  SetLongWord: longword = 7;
  ClearWord: word = 0;
  Zero: word = 0;
  Five: word = 5;
  StoreWord: word = 7;
  StoreWordReversed: word = 7;

procedure ClearByte(p: pbyte);
begin
  if p^ <> 0 then
    p^ := 0;
end;

procedure ClearWordAt(p: pword);
begin
  if p^ <> 0 then
    p^ := 0;
end;

procedure ClearLongWord(p: plongword);
begin
  if p^ <> 0 then
    p^ := 0;
end;

procedure StoreIfDifferent(p: pword; v: word);
begin
  if p^ <> v then
    p^ := v;
end;

procedure StoreIfDifferentReversed(p: pword; v: word);
begin
  if v <> p^ then
    p^ := v;
end;

procedure Check(ok: boolean; row: longint);
begin
  if not ok then
    begin
      writeln('row ', row, ' failed');
      halt(row);
    end;
end;

begin
  ClearByte(@ZeroByte);
  Check(ZeroByte = 0, 1);
  ClearWordAt(@ZeroWord);
  Check(ZeroWord = 0, 2);
  ClearLongWord(@ZeroLongWord);
  Check(ZeroLongWord = 0, 3);
  ClearByte(@SetByte);
  Check(SetByte = 0, 4);
  ClearWordAt(@SetWord);
  Check(SetWord = 0, 5);
  ClearLongWord(@SetLongWord);
  Check(SetLongWord = 0, 6);
  ClearWordAt(@ClearWord);
  Check(ClearWord = 0, 7);
  StoreIfDifferent(@ZeroWord, Zero);
  Check(ZeroWord = 0, 8);
  StoreIfDifferentReversed(@ZeroWord, Zero);
  Check(ZeroWord = 0, 9);
  StoreIfDifferent(@StoreWord, Five);
  Check(StoreWord = 5, 10);
  StoreIfDifferentReversed(@StoreWordReversed, Five);
  Check(StoreWordReversed = 5, 11);
  writeln('ok');
end.
