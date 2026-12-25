{ %OPT=-Ootailrec }

{ A recursive call at the end of a routine becomes a jump, which uses the stack
  frame again. That must not happen while the call can still access a variable
  in this frame: through a pointer, as a parameter that is passed by its
  address, or from a nested routine. }

program ttailframe1;

{$mode objfpc}
{$modeswitch nestedprocvars}

type
  PLink = ^TLink;
  TLink = record
    Prev: PLink;
    Value: LongInt;
  end;
  TBig = array[0..9] of LongInt;
  PBig = ^TBig;
  TDyn = array of LongInt;
  TText = array[0..3] of AnsiChar;
  TBuffer = array[0..39] of AnsiChar;
  TPair = record
    A, B: LongInt;
  end;
  TWrapped = record
    Pad: LongInt;
    Data: array[0..1] of TBuffer;
  end;
  TSmallSet = set of 0..7;
  PSmallSet = ^TSmallSet;
  TNested = procedure is nested;
  TCounted = class(TInterfacedObject)
    destructor Destroy; override;
  end;

var
  Got: LongInt;
  Kept: PLongInt;
  Glob: array[0..1] of LongInt;
  First: Pointer;
  Jumps: LongInt;
  Failed: Boolean;
  Text: AnsiString;
  Released: LongInt;

destructor TCounted.Destroy;
begin
  Inc(Released);
  inherited Destroy;
end;

procedure Check(const Name: ShortString; Value, Expected: LongInt);
begin
  if Value <> Expected then
    begin
      writeln('wrong: ', Name, ' ', Value, ', expected ', Expected);
      Failed := True;
    end;
  Got := 0;
end;

procedure AddrRecord(Level: LongInt; Prev: PLink);
var
  Here: TLink;
begin
  Here.Prev := Prev;
  Here.Value := Level;
  if Level = 3 then
    begin
      Got := Here.Prev^.Value * 100 + Here.Prev^.Prev^.Value * 10 + Here.Prev^.Prev^.Prev^.Value;
      exit;
    end;
  AddrRecord(Level + 1, @Here);
end;

procedure AddrPara(Level: LongInt; P: PLongInt);
begin
  if Level = 2 then
    begin
      Got := P^;
      exit;
    end;
  AddrPara(Level + 1, @Level);
end;

procedure AddrGlobal(Level: LongInt);
var
  Mine: LongInt;
begin
  Mine := Level * 10;
  if Level = 2 then
    begin
      Got := Kept^;
      exit;
    end;
  if Level = 1 then
    Kept := @Mine;
  AddrGlobal(Level + 1);
end;

function AddrFunc(Level: LongInt; P: PLongInt): LongInt;
var
  Mine: LongInt;
begin
  Mine := Level * 10;
  if Level = 2 then
    exit(P^);
  Result := AddrFunc(Level + 1, @Mine);
end;

procedure NestedPara(Level: LongInt; const F: TNested);
var
  Mine: LongInt;

  procedure Tell;
  begin
    Got := Mine;
  end;

begin
  Mine := Level * 10;
  if Level = 2 then
    begin
      F();
      exit;
    end;
  NestedPara(Level + 1, @Tell);
end;

procedure VarPara(Level: LongInt; var V: LongInt);
var
  Mine: LongInt;
begin
  Mine := Level * 10;
  if Level = 2 then
    begin
      Got := V;
      exit;
    end;
  VarPara(Level + 1, Mine);
end;

procedure ConstRefPara(Level: LongInt; constref V: LongInt);
var
  Mine: LongInt;
begin
  Mine := Level * 10;
  if Level = 2 then
    begin
      Got := V;
      exit;
    end;
  ConstRefPara(Level + 1, Mine);
end;

procedure ConstPara(Level: LongInt; const B: TBig);
var
  Mine: TBig;
begin
  Mine[3] := Level * 10;
  if Level = 2 then
    begin
      Got := B[3];
      exit;
    end;
  ConstPara(Level + 1, Mine);
end;

function Reversed(const Old: TBig): TBig;
var
  I: LongInt;
begin
  for I := 0 to 9 do
    Result[I] := 0;
  for I := 0 to 9 do
    Result[I] := Old[9 - I] + 1;
end;

{ the result of the function is in a temporary variable }
procedure ConstTemp(Level: LongInt; const B: TBig);
begin
  if Level = 3 then
    begin
      Got := B[0] * 100 + B[9];
      exit;
    end;
  ConstTemp(Level + 1, Reversed(B));
end;

procedure ConstOpen(Level: LongInt; const O: array of LongInt);
var
  Mine: array[0..1] of LongInt;
begin
  Mine[1] := Level * 10;
  if Level = 2 then
    begin
      Got := O[1];
      exit;
    end;
  ConstOpen(Level + 1, Mine);
end;

procedure DynOpen(Level: LongInt; const O: array of LongInt);
var
  Mine: TDyn;
begin
  Mine := nil;
  SetLength(Mine, 2);
  Mine[1] := Level * 10;
  if Level = 2 then
    begin
      Got := O[1];
      exit;
    end;
  DynOpen(Level + 1, Mine);
end;

procedure DynElement(Level: LongInt; var V: LongInt);
var
  Mine: TDyn;
begin
  if Level = 3 then
    begin
      Got := V;
      exit;
    end;
  Mine := nil;
  SetLength(Mine, 3);
  Mine[1] := V + 1;
  DynElement(Level + 1, Mine[1]);
end;

{ an open array by value is a copy, also after the jump }
procedure ValueOpen(Level: LongInt; O: array of LongInt);
var
  Mine: array[0..1] of LongInt;
begin
  Mine[0] := 0;
  Mine[1] := Level * 10;
  if Level = 2 then
    begin
      Got := O[1];
      exit;
    end;
  ValueOpen(Level + 1, Mine);
end;

procedure ValueOpenGlobal(Level: LongInt; O: array of LongInt);
begin
  O[0] := O[0] + 1;
  if Level = 2 then
    begin
      Got := O[0];
      exit;
    end;
  ValueOpenGlobal(Level + 1, Glob);
end;

procedure ValueOpenPara(Level: LongInt; const C: array of LongInt; O: array of LongInt);
begin
  O[0] := O[0] + 1;
  if Level = 2 then
    begin
      Got := C[0] * 10 + O[0];
      exit;
    end;
  ValueOpenPara(Level + 1, C, C);
end;

{ the routine has to release the copy, also if it goes on with a part of it }
procedure ValueSlice(Level: LongInt; O: array of LongInt);
begin
  Got := Got * 10 + O[0];
  if High(O) > 0 then
    ValueSlice(Level + 1, O[1..High(O)]);
end;

procedure ValueElement(Level: LongInt; O: array of LongInt);
begin
  Got := Got * 10 + O[0];
  if High(O) > 0 then
    ValueElement(Level + 1, O[1]);
end;

procedure ValueEscape(Level: LongInt; O: array of LongInt; P: PLongInt);
begin
  O[0] := Level;
  if Level = 2 then
    begin
      Got := P^;
      exit;
    end;
  ValueEscape(Level + 1, O, @O[0]);
end;

procedure ValueUnaligned(Level: LongInt; O: array of LongInt; P: PLongInt);
begin
  O[0] := Level;
  if Level = 2 then
    begin
      Got := P^;
      exit;
    end;
  ValueUnaligned(Level + 1, O, @unaligned(O[0]));
end;

{ a nested routine reads the address of V from the frame }
procedure NestedVar(Level: LongInt; var V: LongInt; const F: TNested);

  procedure Tell;
  begin
    Got := V;
  end;

begin
  if Level = 2 then
    begin
      F();
      exit;
    end;
  NestedVar(Level + 1, Glob[1 - Level], @Tell);
end;

procedure ArrayPointer(Level: LongInt; P: PAnsiChar);
var
  Mine: TText;
begin
  Mine[0] := Chr(Level * 10);
  Mine[1] := #0;
  if Level = 2 then
    begin
      Got := Ord(P[0]);
      exit;
    end;
  ArrayPointer(Level + 1, Mine);
end;

{ a variable of a managed type starts empty in every call }
procedure EmptyString(Level: LongInt);
var
  Mine: AnsiString;
begin
  Mine := Mine + Chr(Ord('0') + Level);
  if Level = 2 then
    begin
      Text := Mine;
      exit;
    end;
  EmptyString(Level + 1);
end;

procedure EmptyArray(Level: LongInt);
var
  Mine: TDyn;
begin
  SetLength(Mine, Length(Mine) + 1);
  if Level = 2 then
    begin
      Got := Length(Mine);
      exit;
    end;
  EmptyArray(Level + 1);
end;

{ the result of the function lives until the call returns }
function NewCounted: IInterface;
begin
  Result := TCounted.Create;
end;

procedure TempInterface(Level: LongInt; P: Pointer);
begin
  if Level = 3 then
    begin
      Got := Released;
      exit;
    end;
  TempInterface(Level + 1, Pointer(NewCounted));
end;

function Number(Level: LongInt): AnsiString;
begin
  Str(Level * 11, Result);
end;

procedure TempString(Level: LongInt; P, Before: PAnsiChar);
begin
  if Level = 3 then
    begin
      Got := (Ord(P[0]) - Ord('0')) * 10 + Ord(Before[0]) - Ord('0');
      exit;
    end;
  TempString(Level + 1, PAnsiChar(Number(Level)), P);
end;

function Buffer(Level: LongInt): TBuffer;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result[0] := Chr(Level);
end;

procedure TempArray(Level: LongInt; P, Before: PAnsiChar);
begin
  if Level = 3 then
    begin
      Got := Ord(P[0]) * 10 + Ord(Before[0]);
      exit;
    end;
  TempArray(Level + 1, Buffer(Level), P);
end;

function Wrapped(Level: LongInt): TWrapped;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Data[1][0] := Chr(Level);
end;

procedure TempField(Level: LongInt; P, Before: PAnsiChar);
begin
  if Level = 3 then
    begin
      Got := Ord(P[0]) * 10 + Ord(Before[0]);
      exit;
    end;
  TempField(Level + 1, Wrapped(Level).Data[1], P);
end;

{ a function gets the address of a temp and returns a pointer into it }
function FirstOf(const B: TBig): PLongInt;
begin
  Result := @B[0];
end;

function FirstOfOpen(const O: array of LongInt): PLongInt;
begin
  Result := @O[0];
end;

function FirstChar(const S: ShortString): PAnsiChar;
begin
  Result := @S[1];
end;

function Filled(Level: LongInt): TBig;
begin
  Result[0] := Level;
end;

procedure TempHelper(Level: LongInt; P, Before: PLongInt);
begin
  if Level = 3 then
    begin
      Got := P^ * 10 + Before^;
      exit;
    end;
  TempHelper(Level + 1, FirstOf(Filled(Level)), P);
end;

procedure TempOpen(Level: LongInt; P, Before: PLongInt);
begin
  if Level = 3 then
    begin
      Got := P^ * 10 + Before^;
      exit;
    end;
  TempOpen(Level + 1, FirstOfOpen([Level, 7]), P);
end;

function RefOf(constref V: LongInt): PLongInt;
begin
  Result := @V;
end;

function FirstOfVar(var O: array of LongInt): PLongInt;
begin
  Result := @O[0];
end;

function FirstOfOut(out O: array of LongInt): PLongInt;
begin
  Result := @O[0];
end;

{ a helper gets the address of the copy, which the next call uses again }
procedure ValueHelper(Level: LongInt; O: array of LongInt; P: PLongInt);
begin
  O[0] := Level;
  if Level = 2 then
    begin
      Got := P^;
      exit;
    end;
  ValueHelper(Level + 1, O, FirstOfVar(O));
end;

procedure ValueOut(Level: LongInt; O: array of LongInt; P: PLongInt);
begin
  O[0] := Level;
  if Level = 2 then
    begin
      Got := P^;
      exit;
    end;
  ValueOut(Level + 1, O, FirstOfOut(O));
end;

procedure ValueRef(Level: LongInt; O: array of LongInt; P: PLongInt);
begin
  O[0] := Level;
  if Level = 2 then
    begin
      Got := P^;
      exit;
    end;
  ValueRef(Level + 1, O, RefOf(O[0]));
end;

procedure TempScalar(Level: LongInt; P, Before: PLongInt);
begin
  if Level = 3 then
    begin
      Got := P^ * 10 + Before^;
      exit;
    end;
  TempScalar(Level + 1, FirstOfOpen(LongInt(Level + 10)), P);
end;

procedure TempRef(Level: LongInt; P, Before: PLongInt);
begin
  if Level = 3 then
    begin
      Got := P^ * 10 + Before^;
      exit;
    end;
  TempRef(Level + 1, RefOf(LongInt(Level + 10)), P);
end;

function RefSet(constref S: TSmallSet): PSmallSet;
begin
  Result := @S;
end;

{ a constant that is not in memory }
procedure TempSet(Level: LongInt; P, Before: PSmallSet);
begin
  if Level = 3 then
    begin
      Got := Ord(P^ = [1]) * 10 + Ord(Before^ = [0]);
      exit;
    end;
  if Level = 1 then
    TempSet(Level + 1, RefSet([0]), P)
  else
    TempSet(Level + 1, RefSet([1]), P);
end;

function RefReal(constref D: Double): PDouble;
begin
  Result := @D;
end;

procedure TempReal(Level: LongInt; P, Before: PDouble);
begin
  if Level = 3 then
    begin
      Got := Trunc(P^) * 10 + Trunc(Before^);
      exit;
    end;
  if Level = 1 then
    TempReal(Level + 1, RefReal(1.0), P)
  else
    TempReal(Level + 1, RefReal(2.0), P);
end;

procedure TempCast(Level: LongInt; P, Before: PLongInt);
begin
  if Level = 3 then
    begin
      Got := P^ * 10 + Before^;
      exit;
    end;
  TempCast(Level + 1, RefOf(TPair(Int64(Level + 10) * $100000001).A), P);
end;

procedure TempShort(Level: LongInt; C: AnsiChar; P, Before: PAnsiChar);
begin
  if Level = 3 then
    begin
      Got := (Ord(P^) - Ord('0')) * 10 + Ord(Before^) - Ord('0');
      exit;
    end;
  TempShort(Level + 1, Succ(C), FirstChar(C + 'x'), P);
end;

{ a nested routine that is only called }
procedure NestedCall(Level: LongInt);

  function Last: Boolean;
  begin
    Last := Level = 3;
  end;

begin
  Inc(Got, Level);
  if not Last then
    NestedCall(Level + 1);
end;

{ these calls access nothing in the frame, so they stay jumps }

procedure Seen(Frame: Pointer);
begin
  if not Assigned(First) then
    First := Frame
  else if First = Frame then
    Inc(Jumps);
end;

procedure JumpVar(Level: LongInt; var V: LongInt);
begin
  Seen(get_frame);
  Inc(V);
  if Level > 0 then
    JumpVar(Level - 1, V);
end;

procedure JumpPointer(Level: LongInt; var V: TBig; P: PBig);
begin
  Seen(get_frame);
  Inc(V[Level]);
  if Level = 2 then
    JumpPointer(Level - 1, P^, P)
  else if Level > 0 then
    JumpPointer(Level - 1, V, P);
end;

procedure CheckJumps(const Name: ShortString);
begin
  Check(Name, Jumps, 3);
  First := nil;
  Jumps := 0;
end;

var
  A, B: TBig;
  I: LongInt;
begin
  for I := 0 to 9 do
    A[I] := I;
  B := A;
  I := -1;
  AddrRecord(0, nil);
  Check('address of a record', Got, 210);
  AddrPara(0, @I);
  Check('address of a parameter', Got, 1);
  AddrGlobal(0);
  Check('address in a global variable', Got, 10);
  Check('address, function', AddrFunc(0, @I), 10);
  NestedPara(0, nil);
  Check('nested procedure', Got, 10);
  VarPara(0, I);
  Check('var', Got, 10);
  ConstRefPara(0, I);
  Check('constref', Got, 10);
  ConstPara(0, A);
  Check('const', Got, 10);
  ConstTemp(0, A);
  Check('const, function result', Got, 1203);
  ConstOpen(0, [1, 2]);
  Check('const open array', Got, 10);
  DynOpen(0, [1, 2]);
  Check('const open array, dynamic array', Got, 10);
  I := 1;
  DynElement(0, I);
  Check('element of a dynamic array', Got, 4);
  ValueOpen(0, [1, 2]);
  Check('open array by value', Got, 10);
  Glob[0] := 5;
  ValueOpenGlobal(0, Glob);
  Check('open array by value, global variable', Got, 6);
  Check('the global variable', Glob[0], 5);
  ValueOpenPara(0, Glob, Glob);
  Check('open array by value, parameter', Got, 56);
  for I := 1 to 20 do
    begin
      Got := 0;
      ValueSlice(0, [1, 2, 3]);
    end;
  Check('open array by value, slice', Got, 123);
  for I := 1 to 20 do
    begin
      Got := 0;
      ValueElement(0, [4, 5, 6]);
    end;
  Check('open array by value, element', Got, 45);
  ValueEscape(0, [7, 8], nil);
  Check('open array by value, address of an element', Got, 1);
  ValueUnaligned(0, [7, 8], nil);
  Check('open array by value, unaligned element', Got, 1);
  ValueHelper(0, [7, 8], nil);
  Check('open array by value, address by a function', Got, 1);
  ValueOut(0, [7, 8], nil);
  Check('open array by value, address by a function, out', Got, 1);
  ValueRef(0, [7, 8], nil);
  Check('open array by value, address of an element by a function', Got, 1);

  Glob[0] := 7;
  Glob[1] := 8;
  NestedVar(0, I, nil);
  Check('nested procedure with a var parameter', Got, 8);
  ArrayPointer(0, nil);
  Check('array as a pointer', Got, 10);
  EmptyString(0);
  Check('string', Ord(Text = '2'), 1);
  EmptyArray(0);
  Check('dynamic array', Got, 1);
  TempInterface(0, nil);
  Check('interface in a temp', Got, 0);
  Check('interfaces released', Released, 3);
  TempString(0, nil, nil);
  Check('string in a temp', Got, 21);
  TempArray(0, nil, nil);
  Check('array in a temp', Got, 21);
  TempField(0, nil, nil);
  Check('array in a record in a temp', Got, 21);
  TempHelper(0, nil, nil);
  Check('const parameter in a temp', Got, 21);
  TempOpen(0, nil, nil);
  Check('open array in a temp', Got, 21);
  TempScalar(0, nil, nil);
  Check('expression as an open array', Got, 131);
  TempRef(0, nil, nil);
  Check('expression as a constref parameter', Got, 131);
  TempSet(0, nil, nil);
  Check('set constant as a constref parameter', Got, 11);
  TempReal(0, nil, nil);
  Check('real constant as a constref parameter', Got, 21);
  TempCast(0, nil, nil);
  Check('field of an expression', Got, 131);
  TempShort(0, '0', nil, nil);
  Check('short string in a temp', Got, 21);
  NestedCall(0);
  Check('nested function, only called', Got, 6);

  I := 0;
  JumpVar(3, I);
  Check('sum', I, 4);
  CheckJumps('jumps, var');
  JumpPointer(3, A, @B);
  Check('elements', A[3] * 100 + A[2] * 10 + B[1] + B[0], 433);
  CheckJumps('jumps, pointer');

  if Failed then
    halt(1);
  writeln('ok');
end.
