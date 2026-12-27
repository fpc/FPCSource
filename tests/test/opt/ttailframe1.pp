{ %OPT=-Ootailrec }

{ A recursive call at the end of a routine becomes a jump, which uses the stack
  frame again. That must not happen if the call can still access a variable or
  a temp in this frame. }

program ttailframe1;

{$mode objfpc}
{$modeswitch nestedprocvars}

type
  TBig = array[0..9] of LongInt;
  PBig = ^TBig;
  TNested = procedure is nested;

var
  Got, Jumps: LongInt;
  Glob: array[0..1] of LongInt = (7, 8);
  First: Pointer;
  Failed: Boolean;

procedure Check(const Name: ShortString; Value, Expected: LongInt);
begin
  if Value <> Expected then
    begin
      writeln('wrong: ', Name, ' ', Value, ', expected ', Expected);
      Failed := True;
    end;
  Got := 0;
end;

{ variables whose address is taken, or that a nested routine uses }

procedure AddrLocal(Level: LongInt; P: PLongInt);
var
  Mine: LongInt;
begin
  Mine := Level * 10;
  if Level = 2 then
    Got := P^
  else
    AddrLocal(Level + 1, @Mine);
end;

procedure AddrPara(Level: LongInt; P: PLongInt);
begin
  if Level = 2 then
    Got := P^
  else
    AddrPara(Level + 1, @Level);
end;

procedure VarPara(Level: LongInt; var V: LongInt);
var
  Mine: LongInt;
begin
  Mine := Level * 10;
  if Level = 2 then
    Got := V
  else
    VarPara(Level + 1, Mine);
end;

procedure ConstOpen(Level: LongInt; const O: array of LongInt);
var
  Mine: array[0..1] of LongInt;
begin
  Mine[1] := Level * 10;
  if Level = 2 then
    Got := O[1]
  else
    ConstOpen(Level + 1, Mine);
end;

{ a nested routine reads the address of V from the frame }
procedure NestedVar(Level: LongInt; var V: LongInt; const F: TNested);

  procedure Tell;
  begin
    Got := V;
  end;

begin
  if Level = 2 then
    F()
  else
    NestedVar(Level + 1, Glob[1 - Level], @Tell);
end;

{ a variable of a managed type starts empty in every call }
procedure Managed(Level: LongInt);
var
  Mine: AnsiString;
begin
  Mine := Mine + 'x';
  if Level = 2 then
    Got := Length(Mine)
  else
    Managed(Level + 1);
end;

{ by value, an open array is a copy }

procedure ValueOpen(Level: LongInt; O: array of LongInt);
begin
  O[0] := O[0] + 1;
  if Level = 2 then
    Got := O[0]
  else
    ValueOpen(Level + 1, Glob);
end;

procedure ValueConst(Level: LongInt; A: array of const);
begin
  if Level = 2 then
    Got := A[1].VInteger
  else
    ValueConst(Level + 1, [Level, Level]);
end;

{ arguments in a temp }

function Reversed(const Old: TBig): TBig;
var
  I: LongInt;
begin
  for I := 0 to 9 do
    Result[I] := 0;
  for I := 0 to 9 do
    Result[I] := Old[9 - I] + 1;
end;

procedure TempResult(Level: LongInt; const B: TBig);
begin
  if Level = 3 then
    Got := B[0] * 100 + B[9]
  else
    TempResult(Level + 1, Reversed(B));
end;

procedure TempExpr(Level: LongInt; constref V, Before: LongInt);
begin
  if Level = 3 then
    Got := V * 10 + Before
  else
    TempExpr(Level + 1, Level + 0, V);
end;

procedure TempChar(Level: LongInt; const S, Before: ShortString);
begin
  if Level = 3 then
    Got := Ord(S[1]) * 10 + Ord(Before[1])
  else
    TempChar(Level + 1, Chr(Level), S);
end;

{ pointers to a temp }

function Number(Level: LongInt): AnsiString;
begin
  Str(Level, Result);
end;

procedure TempString(Level: LongInt; P, Before: PAnsiChar);
begin
  if Level = 3 then
    Got := (Ord(P[0]) - Ord('0')) * 10 + Ord(Before[0]) - Ord('0')
  else
    TempString(Level + 1, PAnsiChar(Number(Level)), P);
end;

function FirstOf(const O: array of LongInt): PLongInt;
begin
  Result := @O[0];
end;

procedure TempOpen(Level: LongInt; P, Before: PLongInt);
begin
  if Level = 3 then
    Got := P^ * 10 + Before^
  else
    TempOpen(Level + 1, FirstOf([Level, 7]), P);
end;

{ these calls access nothing in the frame, so they stay jumps }

procedure Seen(Frame: Pointer);
begin
  if not Assigned(First) then
    First := Frame
  else if First = Frame then
    Inc(Jumps);
end;

procedure JumpVar(Level: LongInt; var V: TBig; P: PBig);
begin
  Seen(get_frame);
  Inc(V[Level]);
  if Level = 2 then
    JumpVar(Level - 1, P^, P)
  else if Level > 0 then
    JumpVar(Level - 1, V, P);
end;

var
  A, B: TBig;
  I: LongInt;
begin
  for I := 0 to 9 do
    A[I] := I;
  B := A;
  I := -1;
  AddrLocal(0, @I);
  Check('address of a local variable', Got, 10);
  AddrPara(0, @I);
  Check('address of a parameter', Got, 1);
  VarPara(0, I);
  Check('var', Got, 10);
  ConstOpen(0, [1, 2]);
  Check('const open array', Got, 10);
  NestedVar(0, I, nil);
  Check('nested procedure', Got, 8);
  Managed(0);
  Check('string', Got, 1);
  ValueOpen(0, Glob);
  Check('open array by value', Got * 10 + Glob[0], 87);
  ValueConst(0, [6, 7]);
  Check('array of const by value', Got, 1);
  TempResult(0, A);
  Check('function result', Got, 1203);
  TempExpr(0, I, I);
  Check('expression', Got, 21);
  TempChar(0, 'a', 'b');
  Check('char as a string', Got, 21);
  TempString(0, nil, nil);
  Check('pointer to a string', Got, 21);
  TempOpen(0, nil, nil);
  Check('pointer to an open array', Got, 21);

  JumpVar(3, A, @B);
  Check('elements', A[3] * 100 + A[2] * 10 + B[1] + B[0], 433);
  Check('jumps', Jumps, 3);

  if Failed then
    halt(1);
  writeln('ok');
end.
