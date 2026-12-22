{ inline variables: the names of one declaration (var A, B: T) are initialized and finalized
  as separate declarations would be -- when the initialization of a later name raises, the
  earlier names are finalized; when the finalization of a later name raises, the earlier
  names are finalized too }
program tinlvar11;

{$mode delphi}
{$modeswitch inlinevars}

uses
  SysUtils;

type
  TToken = class(TInterfacedObject)
    constructor Create;
    destructor Destroy; override;
  end;

  { raises in the Initialize of the second instance }
  TInitRaises = record
    Id: Integer;
    Token: IInterface;
    class operator Initialize(var aRec: TInitRaises);
    class operator Finalize(var aRec: TInitRaises);
  end;

  { raises in the Finalize of the second instance }
  TFiniRaises = record
    Id: Integer;
    Token: IInterface;
    class operator Initialize(var aRec: TFiniRaises);
    class operator Finalize(var aRec: TFiniRaises);
  end;

var
  Inits, Finis, Live: Integer;

constructor TToken.Create;
begin
  inherited Create;
  Inc(Live);
end;

destructor TToken.Destroy;
begin
  Dec(Live);
  inherited Destroy;
end;

class operator TInitRaises.Initialize(var aRec: TInitRaises);
begin
  Inc(Inits);
  aRec.Id := Inits;
  if aRec.Id = 2 then
    raise Exception.Create('second Initialize');
  aRec.Token := TToken.Create;
end;

class operator TInitRaises.Finalize(var aRec: TInitRaises);
begin
  Inc(Finis);
end;

class operator TFiniRaises.Initialize(var aRec: TFiniRaises);
begin
  Inc(Inits);
  aRec.Id := Inits;
  aRec.Token := TToken.Create;
end;

class operator TFiniRaises.Finalize(var aRec: TFiniRaises);
begin
  Inc(Finis);
  aRec.Token := nil;
  if aRec.Id = 2 then
    raise Exception.Create('second Finalize');
end;

procedure InitRaises;
begin
  var A, B: TInitRaises;
  if A.Id + B.Id = 0 then
    Halt(1);
end;

procedure FiniRaises;
begin
  var A, B: TFiniRaises;
  if A.Id + B.Id <> 3 then
    Halt(2);
end;

procedure ThreeNames;
begin
  var A, B, C: IInterface;
  A := TToken.Create;
  B := TToken.Create;
  C := TToken.Create;
  if Live <> 3 then
    Halt(3);
end;

begin
  Inits := 0; Finis := 0; Live := 0;
  try
    InitRaises;
    Halt(4);
  except
    on E: Exception do
      if E.Message <> 'second Initialize' then
        Halt(5);
  end;
  { A was initialized, so it is finalized: its token is released }
  if (Live <> 0) or (Finis <> 1) then
    Halt(6);

  Inits := 0; Finis := 0; Live := 0;
  try
    FiniRaises;
    Halt(7);
  except
    on E: Exception do
      if E.Message <> 'second Finalize' then
        Halt(8);
  end;
  { B's finalization raised: A is finalized all the same }
  if (Live <> 0) or (Finis <> 2) then
    Halt(9);

  Live := 0;
  ThreeNames;
  if Live <> 0 then
    Halt(10);
  Writeln('ok');
end.
