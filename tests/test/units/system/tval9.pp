{ Val() of a real or a currency ends the text at a #0, as Val() of an integer
  does: what follows the #0 is not read, so the result and the error position
  are those of the text before it, for a ShortString, an AnsiString, a
  UnicodeString and a WideString alike }
program tval9;

{$mode objfpc}{$H+}

var
  ErrCount: LongInt = 0;

procedure Check(const aName: string; aCode, aExpCode: ValSInt; aSame: Boolean);
begin
  if (aCode <> aExpCode) or not aSame then
    begin
      WriteLn('FAIL ', aName, ': code ', aCode, ', expected code ', aExpCode, ', same value: ', aSame);
      Inc(ErrCount);
    end;
end;

{ aText is what precedes the #0; aExpCode is Val()'s error position for aText alone }
procedure Row(const aName, aText, aTail: string; aExpCode: ValSInt);
var
  lFull: string;
  lSgl, lSgl0: Single;
  lDbl, lDbl0: Double;
{$ifdef FPC_HAS_TYPE_EXTENDED}
  lExt, lExt0: Extended;
{$endif}
  lCode, lCode0: ValSInt;
  lShort: ShortString;
  lUni: UnicodeString;
  lWide: WideString;
begin
  lFull := aText + #0 + aTail;
  lShort := lFull;
  lUni := UnicodeString(lFull);
  lWide := lUni;

  Val(aText, lSgl0, lCode0);
  Check(aName + ' single, no #0', lCode0, aExpCode, True);
  Val(lFull, lSgl, lCode);
  Check(aName + ' single', lCode, aExpCode, (lCode0 <> 0) or (lSgl = lSgl0));
  Val(lShort, lSgl, lCode);
  Check(aName + ' single, shortstring', lCode, aExpCode, (lCode0 <> 0) or (lSgl = lSgl0));
  Val(lUni, lSgl, lCode);
  Check(aName + ' single, unicodestring', lCode, aExpCode, (lCode0 <> 0) or (lSgl = lSgl0));

  Val(aText, lDbl0, lCode0);
  Check(aName + ' double, no #0', lCode0, aExpCode, True);
  Val(lFull, lDbl, lCode);
  Check(aName + ' double', lCode, aExpCode, (lCode0 <> 0) or (lDbl = lDbl0));
  Val(lShort, lDbl, lCode);
  Check(aName + ' double, shortstring', lCode, aExpCode, (lCode0 <> 0) or (lDbl = lDbl0));
  Val(lUni, lDbl, lCode);
  Check(aName + ' double, unicodestring', lCode, aExpCode, (lCode0 <> 0) or (lDbl = lDbl0));
  Val(lWide, lDbl, lCode);
  Check(aName + ' double, widestring', lCode, aExpCode, (lCode0 <> 0) or (lDbl = lDbl0));

{$ifdef FPC_HAS_TYPE_EXTENDED}
  Val(aText, lExt0, lCode0);
  Check(aName + ' extended, no #0', lCode0, aExpCode, True);
  Val(lFull, lExt, lCode);
  Check(aName + ' extended', lCode, aExpCode, (lCode0 <> 0) or (lExt = lExt0));
  Val(lShort, lExt, lCode);
  Check(aName + ' extended, shortstring', lCode, aExpCode, (lCode0 <> 0) or (lExt = lExt0));
  Val(lUni, lExt, lCode);
  Check(aName + ' extended, unicodestring', lCode, aExpCode, (lCode0 <> 0) or (lExt = lExt0));
{$endif}
end;

{ the currency reader reads no special values, so it has rows of its own }
procedure CurrRow(const aName, aText, aTail: string; aExpCode: ValSInt; aExpValue: Currency);
var
  lFull: string;
  lCur: Currency;
  lCode: ValSInt;
  lShort: ShortString;
  lUni: UnicodeString;
begin
  lFull := aText + #0 + aTail;
  lShort := lFull;
  lUni := UnicodeString(lFull);
  Val(lFull, lCur, lCode);
  Check(aName + ' currency', lCode, aExpCode, (aExpCode <> 0) or (lCur = aExpValue));
  Val(lShort, lCur, lCode);
  Check(aName + ' currency, shortstring', lCode, aExpCode, (aExpCode <> 0) or (lCur = aExpValue));
  Val(lUni, lCur, lCode);
  Check(aName + ' currency, unicodestring', lCode, aExpCode, (aExpCode <> 0) or (lCur = aExpValue));
end;

{ a ShortString's bounds: an empty text, a full one, a #0 at its last position,
  and a ShortString type shorter than 255 }
procedure Bounds;
var
  lEmpty, lFull, lLast: ShortString;
  lSmall: string[5];
  lDbl: Double;
  lCur: Currency;
  lCode: ValSInt;
begin
  lEmpty := '';
  Val(lEmpty, lDbl, lCode);
  Check('empty double', lCode, 1, True);
  Val(lEmpty, lCur, lCode);
  Check('empty currency', lCode, 1, True);
  lFull := StringOfChar('0', 254) + '7';
  Val(lFull, lDbl, lCode);
  Check('255 characters double', lCode, 0, lDbl = 7);
  Val(lFull, lCur, lCode);
  Check('255 characters currency', lCode, 0, lCur = 7);
  lLast := StringOfChar('0', 253) + '7' + #0;
  Val(lLast, lDbl, lCode);
  Check('#0 at 255 double', lCode, 0, lDbl = 7);
  Val(lLast, lCur, lCode);
  Check('#0 at 255 currency', lCode, 0, lCur = 7);
  lSmall := '1'#0'x';
  Val(lSmall, lDbl, lCode);
  Check('string[5] double', lCode, 0, lDbl = 1);
  Val(lSmall, lCur, lCode);
  Check('string[5] currency', lCode, 0, lCur = 1);
end;

{ a tab before the number: the real readers refuse it, the currency reader that
  some targets use accepts it; a #0 after the number changes neither }
procedure TabRow;
var
  lDbl, lDbl0: Double;
  lCur, lCur0: Currency;
  lCode, lCode0: ValSInt;
begin
  Val(#9'1', lDbl0, lCode0);
  Check('tab double, no #0', lCode0, 1, True);
  Val(#9'1'#0'x', lDbl, lCode);
  Check('tab double', lCode, lCode0, True);
  Val(#9'1', lCur0, lCode0);
  Val(#9'1'#0'x', lCur, lCode);
  Check('tab currency', lCode, lCode0, (lCode0 <> 0) or (lCur = lCur0));
end;

begin
  Row('1', '1', 'x', 0);
  Row('0', '0', 'x', 0);
  Row('1.5', '1.5', 'x', 0);
  Row('1e2', '1e2', 'x', 0);
  Row('signed exponent', '1.5e-2', '7', 0);
  Row('nothing after', '1', '', 0);
  Row('leading space', ' 1', 'x', 0);
  Row('dot', '1.', 'x', 0);
  Row('digits after', '12', '34', 0);
  Row('negative', '-2.25', '9', 0);
  Row('empty exponent', '1e', '5', 3);
  Row('sign only', '-', '1', 2);
  Row('nothing before', '', '1', 1);
  Row('error before', '1x', '', 2);
  Row('special', 'Inf', 'x', 0);
  Row('special, more text', 'Infx', 'x', 1);
  { texts only the correctly rounded readers convert exactly (tval7) }
  Row('exact 1', '1.584563250377521E29', 'x', 0);
  Row('exact 2', '4.383627059105937E-193', '9', 0);
  Row('exact 3', '1.250000000004549E-1', '', 0);
  { exact 1 without an exponent: the #0 follows the digits }
  Row('exact 4', '158456325037752100000000000000', 'x', 0);

  CurrRow('1', '1', 'x', 0, 1);
  CurrRow('0', '0', 'x', 0, 0);
  CurrRow('1.5', '1.5', 'x', 0, 1.5);
  CurrRow('1e2', '1e2', 'x', 0, 100);
  CurrRow('signed exponent', '1.5e-2', '7', 0, 0.015);
  CurrRow('digits after', '12', '34', 0, 12);
  CurrRow('negative', '-2.25', '9', 0, -2.25);
  CurrRow('empty exponent', '1e', '5', 3, 0);
  CurrRow('sign only', '-', '1', 2, 0);
  CurrRow('nothing before', '', '1', 1, 0);
  CurrRow('error before', '1x', '', 2, 0);

  Bounds;
  TabRow;

  if ErrCount <> 0 then
    begin
      WriteLn(ErrCount, ' failures');
      Halt(1);
    end;
  WriteLn('ok');
end.
