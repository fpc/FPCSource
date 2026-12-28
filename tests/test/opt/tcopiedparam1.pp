{ %OPT=-O2 }
{ A small parameter is copied to a local variable that changes, and the
  parameter is read again afterwards. }
program tcopiedparam1;

{$mode objfpc}

var
  Failures: LongInt = 0;

procedure Check(const aName: ShortString; aGot, aWanted: Int64);
begin
  if aGot<>aWanted then
    begin
      WriteLn(aName,': got ',aGot,', wanted ',aWanted);
      Inc(Failures);
    end;
end;

function LowerByte(aValue: Byte): LongInt; noinline;
var
  Target: Byte;
begin
  Target:=aValue;
  if ((aValue or $20)>=Ord('a')) and ((aValue or $20)<=Ord('z')) then
    Target:=Target or $20;
  Result:=Target;
end;

function LowerWord(aValue: Word): LongInt; noinline;
var
  Target: Word;
begin
  Target:=aValue;
  if ((aValue or $20)>=Ord('a')) and ((aValue or $20)<=Ord('z')) then
    Target:=Target or $20;
  Result:=Target;
end;

{ the parameter is not the first one, so it arrives in another register }
function LowerThird(aAt: Pointer; aLen: PtrUInt; aValue: Byte): LongInt; noinline;
var
  Target: Byte;
begin
  Target:=aValue;
  if ((aValue or $20)>=Ord('a')) and ((aValue or $20)<=Ord('z')) then
    Target:=Target or $20;
  Result:=Target;
end;

function AddByte(aValue: Byte): LongInt; noinline;
var
  Target: Byte;
begin
  Target:=aValue;
  if aValue+Int64(100)>160 then
    Target:=Target xor 3;
  Result:=Target;
end;

function AddShortInt(aValue: ShortInt): LongInt; noinline;
var
  Target: ShortInt;
begin
  Target:=aValue;
  if aValue+Int64(100)<60 then
    Target:=Target xor 3;
  Result:=Target;
end;

function AddSmallInt(aValue: SmallInt): LongInt; noinline;
var
  Target: SmallInt;
begin
  Target:=aValue;
  if aValue+Int64(100)<60 then
    Target:=Target xor 3;
  Result:=Target;
end;

function AddLongWord(aValue: LongWord): Int64; noinline;
var
  Target: LongWord;
begin
  Target:=aValue;
  if aValue+Int64(100)>$100000000 then
    Target:=Target xor 3;
  Result:=Target;
end;

function AddLongInt(aValue: LongInt): Int64; noinline;
var
  Target: LongInt;
begin
  Target:=aValue;
  if aValue+Int64(100)<60 then
    Target:=Target xor 3;
  Result:=Target;
end;

{ a 64 bit parameter read as 32 bit }
function CutInt64(aValue: Int64): Int64; noinline;
var
  Target: Int64;
begin
  Target:=aValue;
  if (LongWord(aValue) or $20)>=$80000000 then
    Target:=Target xor 3;
  Result:=Target;
end;

{ a 32 bit parameter that is the index of a load }
function IndexLongWord(aAt: PByte; aIndex: LongWord): LongInt; noinline;
var
  Target: LongWord;
begin
  Target:=aIndex;
  if aAt[aIndex]=Ord('L') then
    Target:=Target xor 3;
  Result:=Target;
end;

function IndexByte(aAt: PByte; aIndex: Byte): LongInt; noinline;
var
  Target: Byte;
begin
  Target:=aIndex;
  if aAt[aIndex]=Ord('L') then
    Target:=Target xor 3;
  Result:=Target;
end;

{ the copy is what is looked for, the parameter decides how it is compared }
function Find(aAt: PByte; aLen: PtrUInt; aValue: Byte): PtrInt; noinline;
var
  Idx: PtrUInt;
  Target,
  Fold: Byte;
begin
  Target:=aValue;
  if ((aValue or $20)>=Ord('a')) and ((aValue or $20)<=Ord('z')) then
    Fold:=$20
  else
    Fold:=0;
  Target:=Target or Fold;
  Idx:=0;
  while (Idx<aLen) and ((aAt[Idx] or Fold)<>Target) do
    Inc(Idx);
  if Idx<aLen then
    Result:=PtrInt(Idx)
  else
    Result:=-1;
end;

{$if not(defined(cpui8086) or defined(cpuavr) or defined(cpuz80))}
{$define SHIFT32}
{ The last use of X2 is a cast to a smaller type. On i386 its sign extension must
  not get lost if there is no register left for the result. A 16-bit processor
  shifts a ShortInt in 16 bits, so the result is another one there. }
type
  TValues = array[0..7] of LongInt;
  TBig = record
    B: Byte;
    S: SmallInt;
    C: LongWord;
    W: Word;
  end;
  TSmall = packed record
    W: Word;
    B: Byte;
    I: ShortInt;
  end;

function CutShortInt(X0, X1: LongWord; X2: Int64; Z: TBig; Y: TSmall; P: PInt64; var A: TValues): LongInt;
var
  V0: SmallInt;
  V1: LongWord;
begin
  V0:=1;
  V1:=LongWord(X0);
  Z.S:=((1-Ord((Byte(Z.B)>=(A[Z.W and 7])))));
  A[Y.B and 7]:=((Ord((Byte(Y.B)=Byte(V0)))));
  Z.W:=((1 or ((ShortInt(X2) shr 1) xor (Int64(V1) shr 19))));
  X1:=LongWord(Y.B);
  Result:=(((LongInt(Z.W) shr 14)+1));
end;

function CallCutShortInt: LongInt;
var
  A: TValues;
  Z: TBig;
  Y: TSmall;
  P: Int64;
begin
  FillChar(A,SizeOf(A),0);
  FillChar(Z,SizeOf(Z),0);
  FillChar(Y,SizeOf(Y),0);
  P:=0;
  { ShortInt(128) shr 1 is $7FFFFFC0 }
  Result:=CutShortInt(0,0,128,Z,Y,@P,A);
end;
{$endif}

const
  Text: array[0..4] of Byte = (Ord('H'),Ord('e'),Ord('L'),Ord('l'),Ord('o'));

begin
  Check('LowerByte H',LowerByte(Ord('H')),Ord('h'));
  Check('LowerByte [',LowerByte(Ord('[')),Ord('['));
  Check('LowerWord H',LowerWord(Ord('H')),Ord('h'));
  Check('LowerWord [',LowerWord(Ord('[')),Ord('['));
  Check('LowerThird H',LowerThird(@Text,Length(Text),Ord('H')),Ord('h'));
  Check('LowerThird [',LowerThird(@Text,Length(Text),Ord('[')),Ord('['));
  Check('AddByte 100',AddByte(100),103);
  Check('AddByte 20',AddByte(20),20);
  Check('AddShortInt -100',AddShortInt(-100),-97);
  Check('AddShortInt 20',AddShortInt(20),20);
  Check('AddSmallInt -1000',AddSmallInt(-1000),-997);
  Check('AddSmallInt 20',AddSmallInt(20),20);
  Check('AddLongWord $FFFFFFF0',AddLongWord($FFFFFFF0),$FFFFFFF3);
  Check('AddLongWord 20',AddLongWord(20),20);
  Check('AddLongInt -1000',AddLongInt(-1000),-997);
  Check('AddLongInt 20',AddLongInt(20),20);
  Check('CutInt64 $1FFFFFFF0',CutInt64($1FFFFFFF0),$1FFFFFFF3);
  Check('CutInt64 $100000010',CutInt64($100000010),$100000010);
  Check('IndexLongWord 2',IndexLongWord(@Text,2),1);
  Check('IndexLongWord 3',IndexLongWord(@Text,3),3);
  Check('IndexByte 2',IndexByte(@Text,2),1);
  Check('IndexByte 3',IndexByte(@Text,3),3);
  Check('Find h',Find(@Text,Length(Text),Ord('h')),0);
  Check('Find l',Find(@Text,Length(Text),Ord('l')),2);
  Check('Find x',Find(@Text,Length(Text),Ord('x')),-1);
{$ifdef SHIFT32}
  Check('CutShortInt 128',CallCutShortInt,4);
{$endif}
  if Failures<>0 then
    Halt(1);
  WriteLn('ok');
end.
