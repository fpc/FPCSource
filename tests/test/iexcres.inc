{ Body of texcres2, texcres4 and texcres5: every raise pattern with a reserve of 3, with allocations failing as cMode says and passing. }

type
  TDestroyRaises = class(TResObj)
    destructor Destroy; override;
  end;

var
  gMode: TFailMode;
  gInner: TResObj;


destructor TDestroyRaises.Destroy;

var
  lInner: TResObj;

begin
  lInner:=gInner;
  gInner:=nil;
  inherited Destroy;
  if lInner<>nil then
    raise lInner;
end;


// Reports a failed check and ends the program with aCode.
procedure Bad(aCode: Integer; const aMsg: ShortString);

begin
  FailMode:=fmNone;
  Writeln('mode ',Ord(gMode),': ',aMsg);
  Halt(aCode);
end;


// Raises and catches one exception.
procedure Simple;

var
  lA: TResObj;
  lCaught: Boolean;

begin
  lA:=TResObj.Create;
  lCaught:=False;
  FailMode:=gMode;
  try
    raise lA;
  except
    on E: TResObj do
      begin
        if (gMode<>fmNone) and (ExceptFrameCount<>0) then
          Bad(10,'a raise without memory has frames');
        lCaught:=E=lA;
      end;
  end;
  FailMode:=fmNone;
  if not lCaught then
    Bad(11,'a simple raise is not caught');
end;


// Raises in a handler and catches that one outside.
procedure InHandler;

var
  lA, lB: TResObj;
  lCaught: Boolean;

begin
  lA:=TResObj.Create;
  lB:=TResObj.Create;
  lCaught:=False;
  FailMode:=gMode;
  try
    try
      raise lA;
    except
      on TResObj do
        raise lB;
    end;
  except
    on E: TResObj do
      lCaught:=E=lB;
  end;
  FailMode:=fmNone;
  if not lCaught then
    Bad(12,'a raise in a handler is not caught outside');
end;


// Raises again with raise; and catches it outside.
procedure Reraise;

var
  lA: TResObj;
  lCaught: Boolean;

begin
  lA:=TResObj.Create;
  lCaught:=False;
  FailMode:=gMode;
  try
    try
      raise lA;
    except
      on TResObj do
        raise;
    end;
  except
    on E: TResObj do
      lCaught:=E=lA;
  end;
  FailMode:=fmNone;
  if not lCaught then
    Bad(13,'a reraise is not caught outside');
end;


// Raises through a finally block.
procedure ThroughFinally;

var
  lA: TResObj;
  lFinally, lCaught: Boolean;

begin
  lA:=TResObj.Create;
  lFinally:=False;
  lCaught:=False;
  FailMode:=gMode;
  try
    try
      raise lA;
    finally
      lFinally:=True;
    end;
  except
    on E: TResObj do
      lCaught:=E=lA;
  end;
  FailMode:=fmNone;
  if not (lFinally and lCaught) then
    Bad(14,'a raise through a finally block is not handled');
end;


// Acquires the exception object in its handler.
procedure Acquire;

var
  lA, lGot: TResObj;

begin
  lA:=TResObj.Create;
  lGot:=nil;
  FailMode:=gMode;
  try
    raise lA;
  except
    lGot:=TResObj(AcquireExceptionObject);
  end;
  FailMode:=fmNone;
  if lGot<>lA then
    Bad(15,'AcquireExceptionObject does not return the raised object');
  lGot.Free;
end;


// Raises in a finally block while another exception passes it.
procedure Abandon;

var
  lA, lB: TResObj;
  lCaught: Boolean;

begin
  lA:=TResObj.Create;
  lB:=TResObj.Create;
  lCaught:=False;
  FailMode:=gMode;
  try
    try
      raise lA;
    finally
      raise lB;
    end;
  except
    on E: TResObj do
      lCaught:=E=lB;
  end;
  FailMode:=fmNone;
  if not lCaught then
    Bad(16,'a raise in a finally block is not caught outside');
end;


// Handles an exception whose destructor raises another.
procedure DestructorRaises;

var
  lD: TDestroyRaises;
  lInner: TResObj;
  lCaught: Boolean;

begin
  lD:=TDestroyRaises.Create;
  lInner:=TResObj.Create;
  gInner:=lInner;
  lCaught:=False;
  FailMode:=gMode;
  try
    try
      raise lD;
    except
      on TResObj do
        ;
    end;
  except
    on E: TResObj do
      lCaught:=E=lInner;
  end;
  FailMode:=fmNone;
  if not lCaught then
    Bad(17,'the exception out of a destructor is not caught outside');
end;


// Holds three exceptions at once, each raised in the handler of the one before.
procedure ThreeDeep;

var
  lA, lB, lC: TResObj;
  lDeepest: Boolean;

begin
  lA:=TResObj.Create;
  lB:=TResObj.Create;
  lC:=TResObj.Create;
  lDeepest:=False;
  FailMode:=gMode;
  try
    raise lA;
  except
    on TResObj do
      try
        raise lB;
      except
        on TResObj do
          try
            raise lC;
          except
            on E: TResObj do
              lDeepest:=E=lC;
          end;
      end;
  end;
  FailMode:=fmNone;
  if not lDeepest then
    Bad(18,'the third nested exception is not caught');
end;


// Runs every pattern aTimes times with allocations failing as aMode says.
procedure RunAll(aMode: TFailMode; aTimes: Integer);

var
  i: Integer;

begin
  gMode:=aMode;
  for i:=1 to aTimes do
    begin
      Simple;
      InHandler;
      Reraise;
      ThroughFinally;
      Acquire;
      Abandon;
      DestructorRaises;
      ThreeDeep;
    end;
end;


begin
  InstallFailingManager(cWithTryGetMem);
  if ReserveExceptionEntries(3)<>3 then
    Bad(1,'ReserveExceptionEntries(3) does not return 3');
  RunAll(fmNone,30);
  RunAll(cMode,30);
  RunAll(fmNone,30);
  Writeln('ok');
end.
