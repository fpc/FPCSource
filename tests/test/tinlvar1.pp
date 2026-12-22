{ inline variables: a managed inline variable is initialized where it is declared and
  finalized at the end of its block, also when the block is left by an exception, Exit,
  Break or Continue; a captured one is not finalized at the end of its block }
program tinlvar1;

{$mode delphi}
{$modeswitch inlinevars}

uses
  SysUtils;

type
  TProc = reference to procedure;

  TLog = class(TInterfacedObject)
    FName: string;
    constructor Create(const aName: string);
    destructor Destroy; override;
  end;

  TGenEnum = class
    FIndex: Integer;
    function MoveNext: Boolean;
    function GetCurrent: IInterface;
    property Current: IInterface read GetCurrent;
  end;

  TGen = class
    function GetEnumerator: TGenEnum;
  end;

  TManaged = record
    V: Integer;
    class operator Initialize(var aDest: TManaged);
    class operator Finalize(var aDest: TManaged);
  end;

var
  Log: string;

procedure Add(const aText: string);
begin
  Log := Log + aText + ' ';
end;

procedure Check(const aExpected: string; aCode: Integer);
begin
  if Log <> aExpected then
    begin
      Writeln('check ', aCode, ' failed: got "', Log, '", expected "', aExpected, '"');
      Halt(aCode);
    end;
  Log := '';
end;

constructor TLog.Create(const aName: string);
begin
  inherited Create;
  FName := aName;
  Add('+' + aName);
end;

destructor TLog.Destroy;
begin
  Add('-' + FName);
  inherited;
end;

function TGenEnum.MoveNext: Boolean;
begin
  Inc(FIndex);
  Result := FIndex <= 2;
end;

function TGenEnum.GetCurrent: IInterface;
begin
  Result := TLog.Create('g' + IntToStr(FIndex));
end;

function TGen.GetEnumerator: TGenEnum;
begin
  Result := TGenEnum.Create;
end;

class operator TManaged.Initialize(var aDest: TManaged);
begin
  aDest.V := 7;
  Add('init');
end;

class operator TManaged.Finalize(var aDest: TManaged);
begin
  Add('fini' + IntToStr(aDest.V));
end;

procedure BlockEnd;
begin
  begin
    var X: IInterface := TLog.Create('a');
    Add('in');
  end;
  Add('out');
end;

procedure LoopBody;
begin
  for var I := 1 to 2 do
    begin
      var X: IInterface;
      if Assigned(X) then
        Add('stale');
      X := TLog.Create('i' + IntToStr(I));
      Add('end' + IntToStr(I));
    end;
  Add('out');
end;

procedure StringPerIteration;
begin
  for var I := 1 to 3 do
    begin
      var S: string;
      Add('[' + S + ']');
      S := 'x' + IntToStr(I);
    end;
end;

procedure ExceptionLeaves;
begin
  try
    begin
      var X: IInterface := TLog.Create('e');
      raise Exception.Create('boom');
    end;
  except
    on E: Exception do
      Add('caught');
  end;
end;

procedure ExitLeaves(aExit: Boolean);
begin
  begin
    var X: IInterface := TLog.Create('x');
    if aExit then
      Exit;
    Add('stay');
  end;
  Add('out');
end;

procedure BreakAndContinue;
begin
  for var I := 1 to 3 do
    begin
      var X: IInterface := TLog.Create('b' + IntToStr(I));
      if I = 1 then
        Continue;
      if I = 2 then
        Break;
      Add('unreached');
    end;
  Add('out');
end;

procedure SingleStatement;
begin
  if Log = '' then
    var X: IInterface := TLog.Create('s');
  Add('out');
end;

procedure ReverseOrder;
begin
  begin
    var A: IInterface := TLog.Create('a');
    var B, C: IInterface;
    B := TLog.Create('b');
    C := TLog.Create('c');
    Add('in');
  end;
  Add('out');
end;

procedure ForInVariable;
var
  G: TGen;
begin
  G := TGen.Create;
  for var X in G do
    Add('elem');
  Add('out');
  G.Free;
end;

{ a managed "for var x in" variable left by Break, Exit, an exception or Continue }
procedure ForInBreak;
var
  G: TGen;
begin
  G := TGen.Create;
  for var X in G do
    begin
      Add('elem');
      Break;
    end;
  Add('out');
  G.Free;
end;

procedure ForInExit(G: TGen);
begin
  for var X in G do
    begin
      Add('elem');
      Exit;
    end;
  Add('unreached');
end;

procedure ForInRaise(G: TGen);
begin
  for var X in G do
    begin
      Add('elem');
      raise Exception.Create('f');
    end;
end;

procedure ForInContinue;
var
  G: TGen;
begin
  G := TGen.Create;
  for var X in G do
    begin
      Add('elem');
      Continue;
    end;
  Add('out');
  G.Free;
end;

{ managed inline variables in the other statement lists: a try part, a finally part, a case
  else and a repeat body (measured the same on Delphi 13.2) }
procedure ListLifetimes(aN: Integer);
var
  I: Integer;
begin
  try
    var A: IInterface := TLog.Create('t');
    Add('try');
  finally
    var B: IInterface := TLog.Create('f');
    Add('fin');
  end;
  case aN of
    0: Add('zero');
  else
    var C: IInterface := TLog.Create('e');
    Add('else');
  end;
  I := 0;
  repeat
    var D: IInterface := TLog.Create('r' + IntToStr(I));
    Inc(I);
  until I = 2;
  Add('out');
end;

type
  TRec = record
    X: Integer;
  end;

{ a managed inline variable declared as a statement on its own lives for that statement: the
  body of else, for and with, a case arm and an "on .. do" (if: SingleStatement, while:
  WhileBody). One name throughout: each statement's scope has ended before the next declares
  it again (measured the same on Delphi 13.2) }
procedure SingleForms(aN: Integer);
var
  I: Integer;
  R: TRec;
begin
  if aN = 0 then
    Add('then')
  else
    var V: IInterface := TLog.Create('else');
  Add('1');
  for I := 0 to 1 do
    var V: IInterface := TLog.Create('f' + IntToStr(I));
  Add('2');
  R.X := 7;
  with R do
    var V: IInterface := TLog.Create('with' + IntToStr(X));
  Add('3');
  case aN of
    1: var V: IInterface := TLog.Create('arm');
  end;
  Add('4');
  try
    raise Exception.Create('x');
  except
    on E: Exception do
      var V: IInterface := TLog.Create('on');
  end;
  Add('5');
end;

{ a managed inline variable of a try part, a finally part, a case else and a repeat body, left
  by Exit (aHow 0), Break (1), Continue (2) and an exception (3): released when its list is
  left, before an enclosing finally or except part runs (measured the same on Delphi 13.2) }
procedure TryLeft(aHow: Integer);
var
  I: Integer;
begin
  for I := 0 to 1 do
    try
      var A: IInterface := TLog.Create('t' + IntToStr(I));
      case aHow of
        0: Exit;
        1: Break;
        2: Continue;
        3: raise Exception.Create('x');
      end;
      Add('unreached');
    finally
      Add('fin');
    end;
  Add('out');
end;

procedure TryExceptPart;
begin
  try
    var A: IInterface := TLog.Create('t');
    raise Exception.Create('x');
  except
    Add('handler');
  end;
  Add('out');
end;

procedure FinallyRaise;
begin
  try
    Add('try');
  finally
    var B: IInterface := TLog.Create('f');
    Add('fin');
    raise Exception.Create('y');
  end;
end;

procedure ElseLeft(aHow: Integer);
var
  I: Integer;
begin
  for I := 0 to 1 do
    case aHow of
      -1: Add('none');
    else
      var C: IInterface := TLog.Create('e' + IntToStr(I));
      case aHow of
        0: Exit;
        1: Break;
        2: Continue;
        3: raise Exception.Create('x');
      end;
      Add('unreached');
    end;
  Add('out');
end;

procedure RepeatLeft(aHow: Integer);
var
  I: Integer;
begin
  I := 0;
  repeat
    var D: IInterface := TLog.Create('r' + IntToStr(I));
    Inc(I);
    case aHow of
      0: Exit;
      1: Break;
      2: if I < 2 then
           Continue;
      3: raise Exception.Create('x');
    end;
    Add('last');
  until I >= 2;
  Add('out');
end;

type
  TLeft = procedure(aHow: Integer);

  TLeftLogs = array[0..3] of string;

const
  TryLeftLogs: TLeftLogs = ('+t0 -t0 fin ', '+t0 -t0 fin out ', '+t0 -t0 fin +t1 -t1 fin out ',
    '+t0 -t0 fin caught ');
  ElseLeftLogs: TLeftLogs = ('+e0 -e0 ', '+e0 -e0 out ', '+e0 -e0 +e1 -e1 out ', '+e0 -e0 caught ');
  RepeatLeftLogs: TLeftLogs = ('+r0 -r0 ', '+r0 -r0 out ', '+r0 -r0 +r1 last -r1 out ',
    '+r0 -r0 caught ');

procedure CheckLeft(aProc: TLeft; const aLogs: TLeftLogs; aCode: Integer);
var
  How: Integer;
begin
  for How := 0 to 3 do
    begin
      try
        aProc(How);
      except
        Add('caught');
      end;
      Check(aLogs[How], aCode + How);
    end;
end;

procedure ManagedRecord;
begin
  Add('enter');
  for var I := 1 to 2 do
    begin
      var R: TManaged;
      Add('v' + IntToStr(R.V));
      R.V := 10 + I;
    end;
  Add('out');
end;

procedure Captured;
var
  P: TProc;
  Q: TProc;
begin
  begin
    var S: string := 'kept';
    var X: IInterface := TLog.Create('c');
    P := procedure begin Add(S) end;
    Q := procedure begin if Assigned(X) then Add('alive') end;
    Add('in');
  end;
  P();
  Q();
  { the captured variables live until the routine ends, as Delphi's do }
  P := nil;
  Q := nil;
  Add('out');
end;

procedure SharedCapture;
var
  Procs: array[1..3] of TProc;
begin
  for var I := 1 to 3 do
    begin
      var J := I;
      Procs[I] := procedure begin Add(IntToStr(J)) end;
    end;
  for var K := 1 to 3 do
    Procs[K]();
end;

procedure SiblingCaptures;
var
  P1, P2: TProc;
begin
  begin
    var A := 1;
    P1 := procedure begin Add(IntToStr(A)) end;
  end;
  begin
    var A := 'two';
    P2 := procedure begin Add(A) end;
  end;
  P1();
  P2();
end;

procedure ConstPerExecution(aN: Integer);
begin
  const C = aN * 2;
  const D: Integer = aN * 3;
  Add(IntToStr(C) + '/' + IntToStr(D));
  for var I := 1 to 2 do
    begin
      const E = I * 10;
      Add(IntToStr(E));
    end;
end;

{ in an exception handler as anywhere else; tinlvar21 has more }
procedure HandlerReraise;
begin
  try
    try
      raise Exception.Create('h');
    except
      on E: Exception do
        begin
          var X: IInterface := TLog.Create('h');
          Add('handler');
          raise;
        end;
    end;
  except
    Add('outer');
  end;
  Add('end');
end;

procedure HandlerLoop;
begin
  try
    raise Exception.Create('l');
  except
    for var I := 1 to 3 do
      begin
        var X: IInterface := TLog.Create('l' + IntToStr(I));
        if I < 3 then
          Continue;
        Add('last');
      end;
  end;
  Add('end');
end;

var
  InitCount, FiniCount, Steps: Integer;

type
  TCounted = record
    V: Integer;
    class operator Initialize(var aDest: TCounted);
    class operator Finalize(var aDest: TCounted);
  end;

  TSimpleProc = procedure;

class operator TCounted.Initialize(var aDest: TCounted);
begin
  aDest.V := 0;
  Inc(InitCount);
end;

class operator TCounted.Finalize(var aDest: TCounted);
begin
  Inc(FiniCount);
end;

{ Finalize knows whether its instance was initialized }
type
  TPaired = record
    Magic: Integer;
    class operator Initialize(var aDest: TPaired);
    class operator Finalize(var aDest: TPaired);
  end;
  TPairedRow = array[0..0] of TPaired;

const
  PairedMagic = 12345;

var
  PairedInits, PairedFinis, PairedBad: Integer;
  PairedRows: array[0..1] of TPairedRow;
  GlobalProc: TProc;
  { the instances initialized and not yet finalized, by address }
  PairedLive: array[0..31] of Pointer;
  PairedLiveCount: Integer;

function PairedLiveIndex(aInstance: Pointer): Integer;
begin
  Result := PairedLiveCount - 1;
  while (Result >= 0) and (PairedLive[Result] <> aInstance) do
    Dec(Result);
end;

class operator TPaired.Initialize(var aDest: TPaired);
begin
  if (PairedLiveIndex(@aDest) >= 0) or (PairedLiveCount > High(PairedLive)) then
    Inc(PairedBad)
  else
    begin
      PairedLive[PairedLiveCount] := @aDest;
      Inc(PairedLiveCount);
    end;
  aDest.Magic := PairedMagic;
  Inc(PairedInits);
end;

class operator TPaired.Finalize(var aDest: TPaired);
var
  Idx: Integer;
begin
  Idx := PairedLiveIndex(@aDest);
  if Idx < 0 then
    Inc(PairedBad)
  else
    begin
      Dec(PairedLiveCount);
      PairedLive[Idx] := PairedLive[PairedLiveCount];
    end;
  aDest.Magic := 0;
  Inc(PairedFinis);
end;

{ every Finalize followed an Initialize of its instance, no instance was initialized twice,
  and as many were finalized as initialized }
procedure CheckPaired(aCode: Integer);
begin
  if (PairedInits = 0) or (PairedInits <> PairedFinis) or (PairedBad <> 0) then
    begin
      Writeln('check ', aCode, ' failed: ', PairedInits, ' Initialize, ', PairedFinis, ' Finalize, ', PairedBad,
        ' out of order');
      Halt(aCode);
    end;
  PairedInits := 0;
  PairedFinis := 0;
end;

{ in a handler every Finalize must follow an Initialize, and each iteration initializes the
  variable again }
procedure HandlerRecord;
var
  Iterations, InitsBefore: Integer;
begin
  Iterations := 0;
  try
    raise Exception.Create('r');
  except
    for var I := 1 to 2 do
      begin
        var R: TCounted;
        R.V := I;
        InitsBefore := PairedInits;
        var Q: TPaired;
        if (Q.Magic <> PairedMagic) or (PairedInits <= InitsBefore) then
          Inc(PairedBad);
        Inc(Iterations);
      end;
  end;
  if Iterations <> 2 then
    Inc(PairedBad);
end;

procedure HandlerConst;
begin
  try
    raise Exception.Create('c');
  except
    on E: Exception do
      begin
        const S: string = 'const';
        Add(S);
      end;
  end;
end;

procedure Named;
begin
  Add('named');
end;

procedure ProcedureValues;
begin
  var P: TSimpleProc := Named;
  var Q: TProc := Named;
  Add('before');
  P();
  Q();
end;

function Step: Integer;
begin
  Inc(Steps);
  Result := Steps;
end;

procedure WhileBody;
begin
  Steps := 0;
  while Step < 3 do
    var X: IInterface := TLog.Create('w' + IntToStr(Steps));
  Add('out');
end;

function OwnNameAgain: Integer;
begin
  begin
    var OwnNameAgain := 2;
    Add(IntToStr(OwnNameAgain));
  end;
  { the function result is visible again }
  OwnNameAgain := 3;
end;

function Keep(const aProc: TProc): TProc;
begin
  GlobalProc := aProc;
  Result := aProc;
end;

{ the closure of a single-statement declaration's initial value captures the variable
  itself: once the declaration has run, the closure sees the value it was assigned }
procedure SelfCapture;
begin
  if Steps >= 0 then
    var P: TProc := Keep(procedure begin if Assigned(P) then Add('self') else Add('none'); P := nil end);
  GlobalProc();
  GlobalProc := nil;
  Add('out');
end;

{ a labelled managed declaration belongs to its block, reached by a jump or not }
procedure LabelledManaged(aJump: Boolean);
label
  L;
begin
  begin
    if aJump then
      goto L;
    Add('skipped');
  L:
    var X: IInterface := TLog.Create('l');
    Add('in');
  end;
  Add('out');
end;

{ the variable of a for var loop captured by anonymous functions is one instance, shared
  by every closure }
procedure CapturedForVar;
var
  Procs: array[1..3] of TProc;
  N: Integer;
begin
  N := 0;
  for var I := 1 to 3 do
    begin
      Inc(N);
      Procs[N] := procedure begin Add(IntToStr(I)) end;
    end;
  for var K := 1 to 3 do
    Procs[K]();
end;

{ inline declarations in generic bodies, one for each specialization }
procedure GenericBlock<T>;
begin
  Add('enter');
  begin
    var V: T;
    var X: IInterface := TLog.Create('g');
    Add('in');
  end;
  Add('out');
end;

type
  TGenHost<T> = class
    procedure Run;
  end;

procedure TGenHost<T>.Run;
begin
  for var I := 1 to 2 do
    begin
      var V: T;
      Add('i' + IntToStr(I));
    end;
  Add('out');
end;

{ inline declarations in routines marked inline: InlinedValue is inlined; InlinedBlock's
  managed variable needs a try..finally, which keeps it from being inlined where a
  try..finally is a nested procedure (as for an explicit try..finally) }
procedure InlinedBlock; inline;
begin
  begin
    var X: IInterface := TLog.Create('n');
    Add('in');
  end;
  Add('out');
end;

function InlinedValue(aN: Integer): Integer; inline;
begin
  var D := aN * 2;
  Result := D + 1;
end;

{ "not inlined" (note 6058) is an error in this routine: the calls must be inlined }
{$push}
{$warn 6058 error}
function InlinedSum: Integer;
begin
  Result := InlinedValue(3) + InlinedValue(4);
end;
{$pop}

{ a captured managed variable is initialized each time its declaration runs }
procedure CapturedPerIteration;
var
  P: TProc;
begin
  for var I := 1 to 2 do
    begin
      var S: string;
      Add('[' + S + ']');
      P := procedure begin Add(S) end;
      S := 'stale';
    end;
  P();
end;

function RaiseCounted: TCounted;
begin
  raise Exception.Create('v');
end;

{ a raising initial value: the initialized variable is still finalized }
procedure RaisingInitialValue(aSingle: Boolean);
begin
  if aSingle then
    var R: TCounted := RaiseCounted
  else
    begin
      var S: TCounted := RaiseCounted;
      S.V := 1;
    end;
end;

{ the same assignment to an ordinary local, the control for RaisingInitialValue }
procedure RaisingLocal;
var
  R: TCounted;
begin
  R := RaiseCounted;
  R.V := 1;
end;

procedure OwnStorage;
var
  PA: Pointer;
begin
  begin
    var A: Integer := 1;
    PA := @A;
  end;
  begin
    var B: Integer := 2;
    if PA = @B then
      Add('shared')
    else
      Add('own');
  end;
end;

begin
  BlockEnd;
  Check('+a in -a out ', 1);
  LoopBody;
  Check('+i1 end1 -i1 +i2 end2 -i2 out ', 2);
  StringPerIteration;
  Check('[] [] [] ', 3);
  ExceptionLeaves;
  Check('+e -e caught ', 4);
  ExitLeaves(True);
  Check('+x -x ', 5);
  ExitLeaves(False);
  Check('+x stay -x out ', 6);
  BreakAndContinue;
  Check('+b1 -b1 +b2 -b2 out ', 7);
  SingleStatement;
  Check('+s -s out ', 8);
  ReverseOrder;
  Check('+a +b +c in -c -b -a out ', 9);
  ForInVariable;
  Check('+g1 elem +g2 -g1 elem -g2 out ', 10);
  ManagedRecord;
  Check('enter init v7 fini11 init v7 fini12 out ', 11);
  Captured;
  Check('+c in kept alive out -c ', 12);
  SharedCapture;
  Check('3 3 3 ', 13);
  SiblingCaptures;
  Check('1 two ', 14);
  ConstPerExecution(1);
  ConstPerExecution(2);
  Check('2/3 10 20 4/6 10 20 ', 15);
  OwnStorage;
  Check('own ', 16);
  HandlerReraise;
  Check('+h handler -h outer end ', 18);
  HandlerLoop;
  Check('+l1 -l1 +l2 -l2 +l3 last -l3 end ', 19);
  InitCount := 0;
  FiniCount := 0;
  PairedInits := 0;
  PairedFinis := 0;
  HandlerRecord;
  if (InitCount = 0) or (InitCount <> FiniCount) then
    begin
      Writeln('check 20 failed: ', InitCount, ' Initialize, ', FiniCount, ' Finalize');
      Halt(20);
    end;
  CheckPaired(20);
  HandlerConst;
  Check('const ', 21);
  ProcedureValues;
  Check('before named named ', 22);
  WhileBody;
  Check('+w1 -w1 +w2 -w2 out ', 23);
  if OwnNameAgain <> 3 then
    Halt(24);
  Check('2 ', 24);
  SelfCapture;
  Check('self out ', 25);
  try
    raise Exception.Create('m');
  except
    const MC: string = 'main';
    Add(MC);
  end;
  Check('main ', 26);
  CapturedPerIteration;
  Check('[] [] stale ', 27);
  InitCount := 0;
  FiniCount := 0;
  try
    RaisingLocal;
  except
  end;
  var LocalInits := InitCount;
  { each path on its own: finalized before the caller's handler runs, and as many
    Initialize calls as for an ordinary local (the declaration's own initialization does
    not keep the function result from being written into the variable directly) }
  for var Single := False to True do
    begin
      InitCount := 0;
      FiniCount := 0;
      var AtHandler := -1;
      try
        RaisingInitialValue(Single);
      except
        AtHandler := FiniCount;
      end;
      if (InitCount = 0) or (InitCount <> FiniCount) or (AtHandler <> FiniCount) then
        begin
          Writeln('check 28 failed (single ', Single, '): ', InitCount, ' Initialize, ', FiniCount,
            ' Finalize, ', AtHandler, ' when the handler ran');
          Halt(28);
        end;
      if InitCount <> LocalInits then
        begin
          Writeln('check 29 failed (single ', Single, '): ', InitCount, ' Initialize, ordinary local ',
            LocalInits);
          Halt(29);
        end;
    end;
  { the main block's inline variables are static }
  try
    raise Exception.Create('s');
  except
    for var I := 1 to 2 do
      begin
        var A: array[0..0] of IInterface;
        A[0] := TLog.Create('a' + IntToStr(I));
        Continue;
      end;
  end;
  Check('+a1 -a1 +a2 -a2 ', 30);
  { an array and a for variable included }
  PairedRows[0][0].Magic := PairedMagic;
  PairedRows[1][0].Magic := PairedMagic;
  PairedInits := 0;
  PairedFinis := 0;
  try
    raise Exception.Create('p');
  except
    for var I := 1 to 2 do
      begin
        var B: TPairedRow;
        if B[0].Magic <> PairedMagic then
          Inc(PairedBad);
        Continue;
      end;
    for var Row in PairedRows do
      if Row[0].Magic <> PairedMagic then
        Inc(PairedBad);
  end;
  CheckPaired(31);
  { a static inline variable an anonymous function uses is not finalized at the end of its
    block }
  begin
    var X: IInterface := TLog.Create('k');
    GlobalProc := procedure begin if Assigned(X) then Add('alive') else Add('dead') end;
  end;
  GlobalProc();
  Check('+k alive ', 32);
  GlobalProc := nil;
  LabelledManaged(True);
  Check('+l in -l out ', 33);
  LabelledManaged(False);
  Check('skipped +l in -l out ', 34);
  CapturedForVar;
  begin
    var First := Copy(Log, 1, Pos(' ', Log));
    if (First = '') or (Log = '1 2 3 ') or (Log <> First + First + First) then
      begin
        Writeln('check 35 failed: got "', Log, '"');
        Halt(35);
      end;
    Log := '';
  end;
  GenericBlock<TManaged>;
  Check('enter init +g in -g fini7 out ', 36);
  GenericBlock<Integer>;
  Check('enter +g in -g out ', 37);
  with TGenHost<TManaged>.Create do
    begin
      Run;
      Free;
    end;
  Check('init i1 fini7 init i2 fini7 out ', 38);
  InlinedBlock;
  Check('+n in -n out ', 39);
  if InlinedSum <> 16 then
    begin
      Writeln('check 40 failed');
      Halt(40);
    end;
  ForInBreak;
  Check('+g1 elem -g1 out ', 41);
  var FG := TGen.Create;
  ForInExit(FG);
  Check('+g1 elem -g1 ', 42);
  try
    ForInRaise(FG);
  except
    Add('caught');
  end;
  Check('+g1 elem -g1 caught ', 43);
  FG.Free;
  ForInContinue;
  Check('+g1 elem +g2 -g1 elem -g2 out ', 44);
  ListLifetimes(1);
  Check('+t try -t +f fin -f +e else -e +r0 -r0 +r1 -r1 out ', 45);
  SingleForms(1);
  Check('+else -else 1 +f0 -f0 +f1 -f1 2 +with7 -with7 3 +arm -arm 4 +on -on 5 ', 46);
  SingleForms(0);
  Check('then 1 +f0 -f0 +f1 -f1 2 +with7 -with7 3 4 +on -on 5 ', 47);
  CheckLeft(TryLeft, TryLeftLogs, 48);
  TryExceptPart;
  Check('+t -t handler out ', 52);
  try
    FinallyRaise;
  except
    Add('caught');
  end;
  Check('try +f fin -f caught ', 53);
  CheckLeft(ElseLeft, ElseLeftLogs, 54);
  CheckLeft(RepeatLeft, RepeatLeftLogs, 58);
  begin
    var M: IInterface := TLog.Create('m');
  end;
  Check('+m -m ', 17);
  Writeln('ok');
end.
