{ %OPT=-O3 -Co }
{ Test Inc/Dec overflow checking with -Co alone (without -Cr),
  including loop strength reduction and constant propagation. }
program tincdecovf;
{$mode objfpc}{$R-}{$Q+}
uses SysUtils;

type
  TOp = (opIncOne, opDecOne, opIncConst, opDecConst, opIncVar, opDecVar);

var
  Failures: LongInt = 0;

procedure Fail(const Msg: string);
begin
  WriteLn('FAIL: ', Msg);
  Inc(Failures);
end;

function RunQ(Op: TOp; Start, Step: QWord; out Value: QWord): LongInt;
begin
  Value := Start;
  Result := 0;
  try
    case Op of
      opIncOne:   Inc(Value);
      opDecOne:   Dec(Value);
      opIncConst: Inc(Value, 3);
      opDecConst: Dec(Value, 3);
      opIncVar:   Inc(Value, Step);
      opDecVar:   Dec(Value, Step);
    end;
  except
    on EIntOverflow do Result := 1;
    on Exception do Result := 2;
  end;
end;

function RunI(Op: TOp; Start, Step: Int64; out Value: Int64): LongInt;
begin
  Value := Start;
  Result := 0;
  try
    case Op of
      opIncOne:   Inc(Value);
      opDecOne:   Dec(Value);
      opIncConst: Inc(Value, 3);
      opDecConst: Dec(Value, 3);
      opIncVar:   Inc(Value, Step);
      opDecVar:   Dec(Value, Step);
    end;
  except
    on EIntOverflow do Result := 1;
    on Exception do Result := 2;
  end;
end;

procedure CheckQ(const Name: string; Op: TOp; Start, Step: QWord; Want: LongInt; WantVal: QWord = 0);
var
  Got: LongInt;
  V: QWord;
begin
  Got := RunQ(Op, Start, Step, V);
  if (Got <> Want) or ((Want = 0) and (V <> WantVal)) then
    Fail(Name);
end;

procedure CheckI(const Name: string; Op: TOp; Start, Step: Int64; Want: LongInt; WantVal: Int64 = 0);
var
  Got: LongInt;
  V: Int64;
begin
  Got := RunI(Op, Start, Step, V);
  if (Got <> Want) or ((Want = 0) and (V <> WantVal)) then
    Fail(Name);
end;

procedure CheckMixed;
var
  q: QWord;
  b: Byte;
  l: LongInt;
  s: LongInt;
  sq: QWord;
  si: Int64;
  Raised: Boolean;
begin
  { QWord stepped by negative LongInt }
  q := 5; s := -1; Raised := False;
  try Inc(q, s); except on EIntOverflow do Raised := True; end;
  if not Raised then Fail('QWord inc by -1');

  q := 5; s := -1; Raised := False;
  try Dec(q, s); except on EIntOverflow do Raised := True; end;
  if not Raised then Fail('QWord dec by -1');

  q := 5; s := 2;
  Inc(q, s);
  if q <> 7 then Fail('QWord inc by +2');
  Dec(q, s);
  if q <> 5 then Fail('QWord dec by +2');

  { Byte stepped by QWord }
  b := 1; sq := High(QWord); Raised := False;
  try Inc(b, sq); except on EIntOverflow do Raised := True; end;
  if not Raised then Fail('Byte inc by High(QWord)');

  b := 0; sq := 1; Raised := False;
  try Dec(b, sq); except on EIntOverflow do Raised := True; end;
  if not Raised then Fail('Byte dec by QWord(1)');

  { LongInt stepped by Int64 }
  l := 1; si := High(Int64); Raised := False;
  try Inc(l, si); except on EIntOverflow do Raised := True; end;
  if not Raised then Fail('LongInt inc by High(Int64)');

  l := -1; si := Low(Int64); Raised := False;
  try Inc(l, si); except on EIntOverflow do Raised := True; end;
  if not Raised then Fail('LongInt inc by Low(Int64)');
end;

var
  Calls: LongInt = 0;
  Arr: array[0..1] of QWord;

function NextIndex: LongInt;
begin
  Inc(Calls);
  Result := 1;
end;

{ Loop strength reduction: temporary steps once past 3 * k, must not raise }
function SumUp(k, n: NativeInt): NativeInt;
var
  i: NativeInt;
begin
  Result := 0;
  for i := 0 to n do
    Result := Result xor (i * k);
end;

function SumDown(k, n: NativeInt): NativeInt;
var
  i: NativeInt;
begin
  Result := 0;
  for i := 0 downto -n do
    Result := Result xor (i * k);
end;

function SourceLoopInc(k, n: NativeInt): NativeInt;
var
  i: NativeInt;
begin
  Result := 0;
  for i := 0 to n do
    Inc(Result, k);
end;

{ Constant propagation: Inc under $Q- followed by $Q+ at end of procedure }
function ConstPropUnchecked: Int64;
var
  i: Int64;
begin
  i := High(Int64);
{$Q-}
  Inc(i);
{$Q+}
  Result := i;
end;

function RuntimeUnchecked(q: QWord): QWord;
begin
{$Q-}
  Inc(q);
{$Q+}
  Result := q;
end;

var
  k: NativeInt;
  Raised: Boolean;
begin
  CheckQ('q inc one', opIncOne, High(QWord) - 1, 0, 0, High(QWord));
  CheckQ('q inc one ovf', opIncOne, High(QWord), 0, 1);
  CheckQ('q dec one', opDecOne, 1, 0, 0, 0);
  CheckQ('q dec one ovf', opDecOne, 0, 0, 1);
  CheckQ('q inc const', opIncConst, High(QWord) - 3, 0, 0, High(QWord));
  CheckQ('q inc const ovf', opIncConst, High(QWord) - 2, 0, 1);
  CheckQ('q dec const', opDecConst, 3, 0, 0, 0);
  CheckQ('q dec const ovf', opDecConst, 2, 0, 1);
  CheckQ('q inc var', opIncVar, 1, High(QWord) - 1, 0, High(QWord));
  CheckQ('q inc var ovf', opIncVar, 2, High(QWord) - 1, 1);
  CheckQ('q dec var', opDecVar, High(QWord), High(QWord), 0, 0);
  CheckQ('q dec var ovf', opDecVar, High(QWord) - 1, High(QWord), 1);
  CheckQ('q inc zero', opIncVar, High(QWord), 0, 0, High(QWord));
  CheckQ('q dec zero', opDecVar, 0, 0, 0, 0);

  CheckI('i inc one', opIncOne, High(Int64) - 1, 0, 0, High(Int64));
  CheckI('i inc one ovf', opIncOne, High(Int64), 0, 1);
  CheckI('i dec one', opDecOne, Low(Int64) + 1, 0, 0, Low(Int64));
  CheckI('i dec one ovf', opDecOne, Low(Int64), 0, 1);
  CheckI('i inc const ovf', opIncConst, High(Int64) - 2, 0, 1);
  CheckI('i dec const ovf', opDecConst, Low(Int64) + 2, 0, 1);
  CheckI('i inc var neg', opIncVar, 0, -5, 0, -5);
  CheckI('i inc var low ovf', opIncVar, -1, Low(Int64), 1);
  CheckI('i inc var high ovf', opIncVar, 1, High(Int64), 1);
  CheckI('i dec var neg', opDecVar, 0, -5, 0, 5);
  CheckI('i dec var high ovf', opDecVar, High(Int64), -1, 1);
  CheckI('i dec var low ovf', opDecVar, Low(Int64), 1, 1);
  CheckI('i inc carry to low', opIncVar, Low(Int64) + 1, -1, 0, Low(Int64));
  CheckI('i dec borrow to high', opDecVar, High(Int64) - 1, -1, 0, High(Int64));
  CheckI('i inc to zero', opIncOne, -1, 0, 0, 0);
  CheckI('i dec to minus one', opDecOne, 0, 0, 0, -1);

  CheckMixed;

  { Complex lvalue must be evaluated once }
  Arr[1] := 5;
  Inc(Arr[NextIndex], 2);
  if (Calls <> 1) or (Arr[1] <> 7) then
    Fail('complex lvalue evaluated more than once');

  { Strength-reduced loops must not falsely overflow; source Inc must }
  k := High(NativeInt) div 3;
  try
    if SumUp(k, 3) <> (k xor (2 * k) xor (3 * k)) then
      Fail('SumUp wrong value');
  except
    on Exception do Fail('SumUp false overflow');
  end;
  try
    if SumDown(k, 3) <> ((-k) xor (-2 * k) xor (-3 * k)) then
      Fail('SumDown wrong value');
  except
    on Exception do Fail('SumDown false overflow');
  end;
  Raised := False;
  try
    SourceLoopInc(k, 3);
  except
    on EIntOverflow do Raised := True;
  end;
  if not Raised then
    Fail('SourceLoopInc did not raise');

  { Unchecked Inc under $Q- with $Q+ later in same proc }
  try
    if ConstPropUnchecked <> Low(Int64) then
      Fail('ConstPropUnchecked wrong value');
    if RuntimeUnchecked(High(QWord)) <> 0 then
      Fail('RuntimeUnchecked wrong value');
  except
    on Exception do Fail('ConstPropUnchecked/RuntimeUnchecked false overflow');
  end;

  if Failures <> 0 then
    Halt(1);
  WriteLn('ok');
end.
