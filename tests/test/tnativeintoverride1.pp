{ %SKIPCPU=jvm }
{ In the Delphi modes, a method with a NativeInt overrides one with a PtrInt, and
  the other way round }
program tnativeintoverride1;

{$mode delphi}

type
  TBase = class
    function Value(I: PtrInt): Integer; virtual;
    procedure Ref(var I: PtrInt); virtual;
    procedure Back(var I: NativeUInt); virtual;
    { an exact match is the better one, whatever comes first }
    function Both(I: PtrInt): Integer; overload; virtual;
    function Both(I: NativeInt): Integer; overload; virtual;
    procedure Add(I: PtrInt); overload; virtual;
    procedure Add(I: NativeInt); overload; virtual;
    { the second one cannot be overridden }
    procedure Sub(I: PtrInt); overload; virtual;
    procedure Sub(I: NativeInt); overload;
  end;

  TChild = class(TBase)
    function Value(I: NativeInt): Integer; override;
    procedure Ref(var I: NativeInt); override;
    procedure Back(var I: PtrUInt); override;
    function Both(I: NativeInt): Integer; overload; override;
    procedure Add(I: NativeInt); overload; override;
    procedure Sub(I: NativeInt); overload; override;
  end;

  TGrandChild = class(TChild)
    function Value(I: PtrInt): Integer; override;
    procedure Ref(var I: PtrInt); override;
  end;

var
  Sum: PtrInt;

function TBase.Value(I: PtrInt): Integer;
begin
  Result := I;
end;

procedure TBase.Ref(var I: PtrInt);
begin
  I := I * 2;
end;

procedure TBase.Back(var I: NativeUInt);
begin
  I := High(NativeUInt);
end;

procedure TBase.Sub(I: PtrInt);
begin
  Sum := Sum - I;
end;

procedure TBase.Sub(I: NativeInt);
begin
  Halt(100);
end;

function TBase.Both(I: PtrInt): Integer;
begin
  Result := 1;
end;

function TBase.Both(I: NativeInt): Integer;
begin
  Result := 2;
end;

procedure TBase.Add(I: PtrInt);
begin
  Sum := Sum + 100 * I;
end;

procedure TBase.Add(I: NativeInt);
begin
  Sum := Sum + I;
end;

function TChild.Value(I: NativeInt): Integer;
begin
  Result := inherited Value(I) + 10;
end;

procedure TChild.Ref(var I: NativeInt);
begin
  { the inherited method without its name, with a var parameter }
  inherited;
  I := I + 1;
end;

procedure TChild.Back(var I: PtrUInt);
begin
  inherited;
  I := I - 1;
end;

procedure TChild.Sub(I: NativeInt);
begin
  { the method that is overridden, not the one with a NativeInt }
  inherited;
end;

function TChild.Both(I: NativeInt): Integer;
begin
  Result := 3;
end;

procedure TChild.Add(I: NativeInt);
begin
  { there is one with a PtrInt, too }
  inherited;
  Sum := Sum + 1000;
end;

function TGrandChild.Value(I: PtrInt): Integer;
begin
  Result := inherited Value(I) + 100;
end;

procedure TGrandChild.Ref(var I: PtrInt);
begin
  inherited Ref(I);
  I := -I;
end;

var
  B: TBase;
  P: PtrInt;
  N: NativeInt;
  U: NativeUInt;
begin
  B := TChild.Create;
  P := 5;
  N := 7;
  if B.Value(5) <> 15 then
    Halt(1);
  B.Ref(P);
  if P <> 11 then
    Halt(2);
  U := 0;
  B.Back(U);
  if U <> High(NativeUInt) - 1 then
    Halt(3);
  if (B.Both(P) <> 1) or (B.Both(N) <> 3) then
    Halt(4);
  B.Add(N);
  if Sum <> 1007 then
    Halt(5);
  B.Sub(P);
  if Sum <> 996 then
    Halt(8);
  B.Free;
  B := TGrandChild.Create;
  if B.Value(5) <> 115 then
    Halt(6);
  P := 5;
  B.Ref(P);
  if P <> -11 then
    Halt(7);
  B.Free;
  WriteLn('ok');
end.
