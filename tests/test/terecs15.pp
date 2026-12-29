program terecs15;

{$mode delphi}
{$modeswitch typehelpers}

type

  { TRec }

  TRec = record
  private
    X: Integer;
    Y: Integer;
  public
    // delphi does not allow constructors without arguments
    constructor CreateAndTest(dummy: byte);
    constructor Create(dummy: boolean); overload;
    constructor Create(AX, AY: Integer); overload;
    constructor Create(AY: Integer); overload;
  end;

  { TManaged }

  TManaged = record
    S: AnsiString;
    I: IInterface;
    constructor Create(const AText: AnsiString); overload;
    constructor Create(ANumber: Integer); overload;
  end;

  TCounted = class(TInterfacedObject)
    destructor Destroy; override;
  end;

  TStringHelper = type helper for AnsiString
    constructor Create(AChar: AnsiChar; ACount: Integer);
  end;

  TDerivedHelper = type helper(TStringHelper) for AnsiString
    constructor CreateY(ACount: Integer);
  end;

var
  Freed: Integer;

{ TRec }

constructor TRec.CreateAndTest(dummy: byte);
begin
  X := 1;
  if X <> 1 then
    halt(1);
  Y := 2;
  if Y <> 2 then
    halt(2);
end;

constructor TRec.Create(dummy: boolean);
begin
  X := 10;
  Y := 20;
end;

constructor TRec.Create(AX, AY: Integer);
begin
  X := AX;
  Y := AY;
end;

constructor TRec.Create(AY: Integer);
begin
  Create(false);
  Y := AY;
end;

{ TManaged }

constructor TManaged.Create(const AText: AnsiString);
begin
  S := AText + '!';
  I := TCounted.Create;
end;

constructor TManaged.Create(ANumber: Integer);
begin
  Create(AnsiString('number'));
end;

destructor TCounted.Destroy;
begin
  Inc(Freed);
  inherited;
end;

constructor TStringHelper.Create(AChar: AnsiChar; ACount: Integer);
begin
  Self := StringOfChar(AChar, ACount);
end;

constructor TDerivedHelper.CreateY(ACount: Integer);
begin
  inherited Create('y', ACount);
end;

procedure TestRec(R: TRec; ExpectedX, ExpectedY: Integer; ErrorX, ErrorY: Integer);
begin
  if R.X <> ExpectedX then
    halt(ErrorX);
  if R.Y <> ExpectedY then
    halt(ErrorY);
end;

{ called for a variable, a constructor leaves the managed fields it has filled }
procedure TestManaged(var P: TManaged);
var
  L: TManaged;
  S: AnsiString;
begin
  P.Create('var');
  if (P.S <> 'var!') or not Assigned(P.I) then
    halt(11);
  L.Create(1);
  if (L.S <> 'number!') or not Assigned(L.I) then
    halt(12);
  S.Create('x', 3);
  if S <> 'xxx' then
    halt(13);
  S.CreateY(2);
  if S <> 'yy' then
    halt(14);
  if Freed <> 0 then
    halt(15);
  { called for the type, it fills a temp, which is released }
  TManaged.Create('temp');
  if Freed <> 1 then
    halt(16);
end;

var
  R: TRec;
  M: TManaged;
begin
  R.CreateAndTest(0);
  R := TRec.Create(false);
  if R.X <> 10 then
    halt(3);
  if R.Y <> 20 then
    halt(4);
  TestRec(TRec.Create(1, 2), 1, 2, 5, 6);
  TestRec(TRec.Create(2), 10, 2, 7, 8);
  // delphi has an internal error here
  TestRec(R.Create(false), 10, 20, 9, 10);
  TestManaged(M);
end.

