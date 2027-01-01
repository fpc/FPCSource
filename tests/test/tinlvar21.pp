{ managed inline variables in an exception handler are finalized at the end of their block
  there too, whatever leaves it: a bare raise (after which the handler outside gets the same
  exception, raised at the same address), Break and Continue of a loop around the block or in
  it, Exit, another exception; also from a handler inside the block. They go innermost first,
  before anything outside the handler runs, as in Delphi 13.2 }
program tinlvar21;

{$mode objfpc}
{$modeswitch advancedrecords}
{$modeswitch inlinevars}

uses
  SysUtils;

type
  TLog = class(TInterfacedObject)
    Name: string;
    constructor Create(const aName: string);
    destructor Destroy; override;
  end;

  { its finalization raises }
  TRaises = record
    Armed: Boolean;
    class operator Initialize(var a: TRaises);
    class operator Finalize(var a: TRaises);
  end;

var
  failed: Boolean;
  Log: string;
  FirstException: TObject;
  FirstAddress: CodePointer;

procedure Add(const aText: string);
begin
  Log := Log + aText + ' ';
end;

procedure Check(const aRow, aWant: string);
begin
  if Log <> aWant then
    begin
      Writeln(aRow, ': ', Log, ', expected ', aWant);
      failed := True;
    end;
  Log := '';
end;

constructor TLog.Create(const aName: string);
begin
  inherited Create;
  Name := aName;
  Add('+' + Name);
end;

destructor TLog.Destroy;
begin
  Add('-' + Name);
  inherited Destroy;
end;

class operator TRaises.Initialize(var a: TRaises);
begin
  a.Armed := False;
end;

class operator TRaises.Finalize(var a: TRaises);
begin
  if not a.Armed then
    exit;
  a.Armed := False;
  Add('fin');
  raise Exception.Create('from Finalize');
end;

procedure NoteFirst;
begin
  FirstException := ExceptObject;
  FirstAddress := ExceptAddr;
end;

procedure NoteOuter;
begin
  Add('outer');
  if ExceptObject <> FirstException then
    Add('another exception');
  if ExceptAddr <> FirstAddress then
    Add('another address');
end;

{ aHow 0: raise, 1: Break, 2: Continue, 3: Exit, 4: another exception, 5: to the end }
procedure InBlocks(aHow: Integer);
var
  i: Integer;
begin
  for i := 1 to 2 do
    begin
      try
        raise Exception.Create('x');
      except
        NoteFirst;
        var A: IInterface := TLog.Create('a');
        begin
          var B: IInterface := TLog.Create('b');
          case aHow of
            0: raise;
            1: Break;
            2: Continue;
            3: Exit;
            4: raise Exception.Create('y');
          end;
          var C: IInterface := TLog.Create('c');
          Add('end');
        end;
      end;
      Add('next');
    end;
  Add('done');
end;

procedure CallInBlocks(aHow: Integer);
begin
  try
    InBlocks(aHow);
  except
    NoteOuter;
  end;
end;

{ from loops inside the block, whose own Break and Continue stay theirs }
procedure InLoops(aRaise: Boolean);
var
  i, j: Integer;
begin
  try
    raise Exception.Create('x');
  except
    NoteFirst;
    var A: IInterface := TLog.Create('a');
    for i := 1 to 3 do
      begin
        if i = 1 then
          Continue;
        var B: IInterface := TLog.Create('b' + IntToStr(i));
        j := 0;
        while True do
          begin
            Inc(j);
            if aRaise and (i = 2) and (j = 2) then
              raise;
            if j = 3 then
              Break;
          end;
        Add('j' + IntToStr(j));
      end;
    Add('behind');
  end;
end;

{ from a loop over a managed variable, and from one over a class enumerator's }
type
  TEnum = class
    FPos: Integer;
    destructor Destroy; override;
    function MoveNext: Boolean;
    function GetCurrent: IInterface;
    property Current: IInterface read GetCurrent;
  end;

  TList = class
    function GetEnumerator: TEnum;
  end;

destructor TEnum.Destroy;
begin
  Add('-enum');
  inherited Destroy;
end;

function TEnum.MoveNext: Boolean;
begin
  Inc(FPos);
  Result := FPos <= 2;
end;

function TEnum.GetCurrent: IInterface;
begin
  Result := TLog.Create('e' + IntToStr(FPos));
end;

function TList.GetEnumerator: TEnum;
begin
  Result := TEnum.Create;
end;

procedure InForVar(aList: TList; aRaise: Boolean);
begin
  try
    raise Exception.Create('x');
  except
    NoteFirst;
    for var X in aList do
      begin
        var A: IInterface := X;
        if aRaise and Assigned(A) then
          raise;
      end;
    Add('behind');
  end;
end;

{ from a handler inside the block: its bare raise is its own, but its Break and Continue leave
  the block as well when the loop is outside }
procedure InHandler(aHow: Integer);
var
  i: Integer;
begin
  for i := 1 to 2 do
    begin
      try
        raise Exception.Create('x');
      except
        NoteFirst;
        var A: IInterface := TLog.Create('a');
        try
          try
            raise Exception.Create('inside');
          except
            var B: IInterface := TLog.Create('b');
            case aHow of
              0: raise;
              1: Break;
              2: Continue;
            end;
          end;
        except
          on E: Exception do
            Add(E.Message);
        end;
        if i = 2 then
          raise;
      end;
      Add('next');
    end;
end;

{ the handler is entered again after a path that raised }
procedure Again;
var
  i: Integer;
begin
  for i := 1 to 3 do
    try
      try
        raise Exception.Create('x');
      except
        NoteFirst;
        var A: IInterface := TLog.Create('a' + IntToStr(i));
        if i = 2 then
          Continue;
        if i = 1 then
          raise;
        Add('last');
      end;
    except
      NoteOuter;
    end;
end;

{ a declaration that is not reached, and one in a block of its own }
procedure NotReached(aEarly: Boolean);
begin
  try
    try
      raise Exception.Create('x');
    except
      NoteFirst;
      if aEarly then
        raise;
      var A: IInterface := TLog.Create('a');
      if Assigned(A) then
        begin
          var B: IInterface := TLog.Create('b');
        end;
      raise;
    end;
  except
    NoteOuter;
  end;
end;

{ an exception from the finalization takes the place of the one raised again }
procedure FinalizeRaises;
begin
  try
    try
      raise Exception.Create('x');
    except
      var R: TRaises;
      R.Armed := True;
      raise;
    end;
  except
    on E: Exception do
      Add(E.Message);
  end;
end;

var
  List: TList;
begin
  failed := False;
  CallInBlocks(0);
  Check('blocks, raise', '+a +b -b -a outer ');
  CallInBlocks(1);
  Check('blocks, break', '+a +b -b -a done ');
  CallInBlocks(2);
  Check('blocks, continue', '+a +b -b -a +a +b -b -a done ');
  CallInBlocks(3);
  Check('blocks, exit', '+a +b -b -a ');
  CallInBlocks(4);
  Check('blocks, another exception', '+a +b -b -a outer another exception another address ');
  CallInBlocks(5);
  Check('blocks, to the end', '+a +b +c end -c -b -a next +a +b +c end -c -b -a next done ');
  try
    InLoops(True);
  except
    NoteOuter;
  end;
  Check('loops, raise', '+a +b2 -b2 -a outer ');
  InLoops(False);
  Check('loops, their own break and continue', '+a +b2 j3 -b2 +b3 j3 -b3 behind -a ');
  List := TList.Create;
  try
    InForVar(List, True);
  except
    NoteOuter;
  end;
  Check('for var, raise', '+e1 -enum -e1 outer ');
  InForVar(List, False);
  Check('for var, to the end', '+e1 +e2 -e1 -enum -e2 behind ');
  List.Free;
  try
    InHandler(0);
  except
    NoteOuter;
  end;
  Check('inner handler, its own raise', '+a +b -b inside -a next +a +b -b inside -a outer ');
  InHandler(1);
  Check('inner handler, break', '+a +b -b -a ');
  InHandler(2);
  Check('inner handler, continue', '+a +b -b -a +a +b -b -a ');
  Again;
  Check('the handler again', '+a1 -a1 outer +a2 -a2 +a3 last -a3 ');
  NotReached(True);
  Check('not reached', 'outer ');
  NotReached(False);
  Check('reached', '+a +b -b -a outer ');
  FinalizeRaises;
  Check('finalize raises', 'fin from Finalize ');
  if failed then
    Halt(1);
  Writeln('ok');
end.
