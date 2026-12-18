{ TExtended80Rec.Sign sets and clears the sign bit, issue #42211 }
program tw42211;

{$mode objfpc}{$h+}

{$ifdef FPC_HAS_TYPE_EXTENDED}
const
  Values: array[0..5] of Extended = (1.5, -1.5, 0.0, 1e4000, -3.0e-4940, 123456.789);

var
  lRec: TExtended80Rec;
  lIndex: Integer;
  lSign: Boolean;
  lExp, lFrac: QWord;
{$endif FPC_HAS_TYPE_EXTENDED}

begin
{$ifdef FPC_HAS_TYPE_EXTENDED}
  for lIndex:=Low(Values) to High(Values) do
    for lSign:=False to True do
      begin
      lRec.Value:=Values[lIndex];
      lExp:=lRec.Exp;
      lFrac:=lRec.Frac;
      lRec.Sign:=lSign;
      if (lRec.Sign<>lSign) or (lRec.Exp<>lExp) or (lRec.Frac<>lFrac) then
        begin
        writeln('Failed: Sign:=',lSign,' on ',Values[lIndex],' gives ',lRec.Value);
        halt(1+lIndex);
        end;
      end;
{$endif FPC_HAS_TYPE_EXTENDED}
  writeln('ok');
end.
