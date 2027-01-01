{ a bare raise inside a for..in loop over a class enumerator, in an exception handler:
  the enumerator is destroyed, and the handler's exception reaches the next handler.
  Each row logs what runs in which order }
program tforinraise1;

{$mode objfpc}{$h+}

uses
  SysUtils;

type
  TEnum = class
  private
    FName: string;
    FIndex, FCount: Integer;
    function GetCurrent: Integer;
  public
    constructor Create(const aName: string; aCount: Integer);
    destructor Destroy; override;
    function MoveNext: Boolean;
    property Current: Integer read GetCurrent;
  end;

  TColl = class
    Name: string;
    Count: Integer;
    constructor Create(const aName: string; aCount: Integer);
    function GetEnumerator: TEnum;
  end;

  ETest = class(Exception)
    destructor Destroy; override;
  end;

  TRow = procedure;

var
  Log: string;
  Raised: TObject;
  Alive, Freed: Integer;
  RaiseInDestructor: Boolean;
  A, B, N: TColl;
  failed: Boolean;

procedure Note(const S: string);
begin
  if Log <> '' then
    Log := Log + ' ';
  Log := Log + S;
end;

constructor TEnum.Create(const aName: string; aCount: Integer);
begin
  FName := aName;
  FCount := aCount;
  Inc(Alive);
end;

destructor TEnum.Destroy;
begin
  Note('-' + FName);
  Dec(Alive);
  if RaiseInDestructor then
    raise Exception.Create('destructor');
  inherited;
end;

function TEnum.GetCurrent: Integer;
begin
  Result := FIndex;
end;

function TEnum.MoveNext: Boolean;
begin
  Inc(FIndex);
  Result := FIndex <= FCount;
end;

constructor TColl.Create(const aName: string; aCount: Integer);
begin
  Name := aName;
  Count := aCount;
end;

function TColl.GetEnumerator: TEnum;
begin
  if Count < 0 then
    Result := nil
  else
    Result := TEnum.Create(Name, Count);
end;

destructor ETest.Destroy;
begin
  Inc(Freed);
  inherited;
end;

procedure Throw;
begin
  Raised := ETest.Create('x');
  raise Raised;
end;

procedure Plain;
var
  x: Integer;
begin
  try
    Throw;
  except
    for x in A do
      begin
        Note(IntToStr(x));
        if x = 2 then
          raise;
      end;
    Note('not here');
  end;
end;

procedure OnHandler;
var
  x: Integer;
begin
  try
    Throw;
  except
    on E: ETest do
      for x in A do
        raise;
  end;
end;

procedure NotReached;
var
  x: Integer;
begin
  try
    Throw;
  except
    for x in A do
      if x = 9 then
        raise;
    Note('after');
  end;
  Note('done');
end;

procedure InnerLoops;
var
  x, i, j: Integer;
begin
  try
    Throw;
  except
    for x in A do
      begin
        for i := 1 to 3 do
          begin
            j := 0;
            repeat
              Inc(j);
              if j = 1 then
                continue;
              Note(IntToStr(x) + IntToStr(i) + IntToStr(j));
              if (i = 2) and (j = 2) then
                raise;
              if j = 3 then
                break;
            until j > 5;
            Note('next');
          end;
        Note('not here');
      end;
    Note('not here');
  end;
end;

procedure WhileLoop;
var
  x, i: Integer;
begin
  try
    Throw;
  except
    for x in A do
      begin
        i := 0;
        while i < 5 do
          begin
            Inc(i);
            if x = 1 then
              break;
            Note(IntToStr(i));
            if i = 2 then
              raise;
          end;
        Note('left');
      end;
  end;
end;

procedure Nested;
var
  x, y: Integer;
begin
  try
    Throw;
  except
    for x in A do
      begin
        for y in B do
          begin
            Note(IntToStr(x) + IntToStr(y));
            if (x = 2) and (y = 1) then
              raise;
          end;
        Note('inner done');
      end;
    Note('not here');
  end;
end;

{ loops of other kinds, and a try-finally, in the loop that the raise leaves }
procedure OtherLoops;
var
  x: Integer;
  c: Char;
  v: array[0..1] of Integer;
  y: Integer;
begin
  v[0] := 5;
  v[1] := 6;
  try
    Throw;
  except
    for x in A do
      begin
        try
          Note('try');
        finally
          Note('finally');
        end;
        for c in 'ab' do
          for y in v do
            begin
              Note(c + IntToStr(y));
              if (c = 'b') and (y = 5) then
                raise;
            end;
        Note('not here');
      end;
  end;
end;

{ a raise of another exception is no re-raise }
procedure OtherException;
var
  x: Integer;
begin
  try
    Throw;
  except
    for x in A do
      raise Exception.Create('new');
  end;
end;

{ no enumerator: the loop does not run }
procedure NilEnumerator;
var
  x: Integer;
begin
  try
    Throw;
  except
    for x in N do
      raise;
    Note('after');
  end;
end;

{ the raise is the nested handler's }
procedure NestedHandler;
var
  x: Integer;
begin
  try
    Throw;
  except
    for x in A do
      try
        raise Exception.Create('nested');
      except
        Note('nested');
        raise;
      end;
  end;
end;

{ a loop in the nested handler, itself in a loop }
procedure LoopInNestedHandler;
var
  x, y: Integer;
begin
  try
    Throw;
  except
    for x in A do
      begin
        try
          try
            raise Exception.Create('nested');
          except
            for y in B do
              raise;
          end;
        except
          on E: Exception do
            Note(E.Message);
        end;
        if x = 2 then
          raise;
      end;
  end;
end;

{ the handler is entered twice, and only the first time the raise is reached }
procedure Twice;
var
  i, x: Integer;
begin
  for i := 1 to 2 do
    try
      try
        Throw;
      except
        for x in A do
          if i = 1 then
            raise;
        Note('end ' + IntToStr(i));
      end;
    except
      Note('caught ' + IntToStr(i));
    end;
end;

procedure DestructorRaises;
var
  x: Integer;
begin
  RaiseInDestructor := True;
  try
    Throw;
  except
    for x in A do
      raise;
  end;
end;

function InFunction: Integer;
var
  x: Integer;
begin
  Result := 1;
  try
    Throw;
  except
    for x in A do
      case x of
        1:
          Result := 2;
        2:
          raise;
      end;
  end;
end;

procedure CallFunction;
begin
  Note(IntToStr(InFunction));
end;

procedure Row(const aName: string; aProc: TRow; const aWant: string; aFreed: Integer);
begin
  Log := '';
  Raised := nil;
  Alive := 0;
  Freed := 0;
  RaiseInDestructor := False;
  try
    aProc();
  except
    on E: Exception do
      if E = Raised then
        Note('same')
      else
        Note(E.Message);
  end;
  if (Log <> aWant) or (Alive <> 0) or (Freed <> aFreed) then
    begin
      Writeln(aName, ': "', Log, '", expected "', aWant, '"; enumerators left ', Alive,
        ', exceptions freed ', Freed, ' of ', aFreed);
      failed := True;
    end;
end;

begin
  failed := False;
  A := TColl.Create('A', 3);
  B := TColl.Create('B', 2);
  N := TColl.Create('N', -1);
  Row('plain', @Plain, '1 2 -A same', 1);
  Row('on handler', @OnHandler, '-A same', 1);
  Row('not reached', @NotReached, '-A after done', 1);
  Row('inner loops', @InnerLoops, '112 113 next 122 -A same', 1);
  Row('while loop', @WhileLoop, 'left 1 2 -A same', 1);
  Row('nested', @Nested, '11 12 -B inner done 21 -B -A same', 1);
  Row('other loops', @OtherLoops, 'try finally a5 a6 b5 -A same', 1);
  Row('other exception', @OtherException, '-A new', 1);
  Row('nil enumerator', @NilEnumerator, 'after', 1);
  Row('nested handler', @NestedHandler, 'nested -A nested', 1);
  Row('loop in nested handler', @LoopInNestedHandler, '-B nested -B nested -A same', 1);
  Row('twice', @Twice, '-A caught 1 -A end 2', 2);
  Row('destructor raises', @DestructorRaises, '-A destructor', 1);
  Row('function', @CallFunction, '-A same', 1);
  A.Free;
  B.Free;
  N.Free;
  if failed then
    Halt(1);
  Writeln('ok');
end.
