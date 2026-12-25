{ %SKIPCPU=jvm }

{ In Delphi, the index of a property fits an accessor with an Integer and with any
  enumeration }
program tpropindexenum1;

{$mode delphi}

uses
  TypInfo;

type
  TColor = (cRed, cGreen, cBlue);
  TOther = (oOne, oTwo, oThree);

  TTest = class
  private
    FLast: Integer;
    function GetInt(I: Integer): Integer;
    procedure SetInt(I: Integer; V: Integer);
    function GetColor(I: TColor): Integer;
    procedure SetOther(I: TOther; V: Integer);
    { the index follows the parameters of the property }
    function GetItem(const Name: ShortString; I: Integer): Integer;
    procedure SetItem(const Name: ShortString; I: TColor; V: Integer);
    class function GetClass(I: Integer): Integer; static;
  public
    property EnumInt: Integer index cGreen read GetInt write SetInt;
    property IntEnum: Integer index 2 read GetColor write SetOther;
    property Mixed: Integer index cBlue read GetInt write SetOther;
    { the accessor gets the low byte }
    property Outside: Integer index 300 read GetColor;
    property Items[const Name: ShortString]: Integer index cGreen read GetItem write SetItem;
    class property ClassValue: Integer index cBlue read GetClass;
  end;

  TDerived = class(TTest)
  public
    property Mixed;
  end;

  {$M+}
  TStored = class
  private
    FValue: Integer;
    function StoredInt(I: Integer): Boolean;
    function StoredOther(I: TOther): Boolean;
  published
    property A: Integer index cGreen read FValue stored StoredInt;
    property B: Integer index cBlue read FValue stored StoredInt;
    property C: Integer index cGreen read FValue stored StoredOther;
    property D: Integer index 2 read FValue stored StoredOther;
  end;
  {$M-}

function TTest.GetInt(I: Integer): Integer;
begin
  Result := 10 + I;
end;

procedure TTest.SetInt(I: Integer; V: Integer);
begin
  FLast := 100 * I + V;
end;

function TTest.GetColor(I: TColor): Integer;
begin
  Result := 20 + Ord(I);
end;

procedure TTest.SetOther(I: TOther; V: Integer);
begin
  FLast := 200 * Ord(I) + V;
end;

function TTest.GetItem(const Name: ShortString; I: Integer): Integer;
begin
  Result := Length(Name) * 10 + I;
end;

procedure TTest.SetItem(const Name: ShortString; I: TColor; V: Integer);
begin
  FLast := Length(Name) * 1000 + 100 * Ord(I) + V;
end;

class function TTest.GetClass(I: Integer): Integer;
begin
  Result := 30 + I;
end;

function TStored.StoredInt(I: Integer): Boolean;
begin
  Result := I = 2;
end;

function TStored.StoredOther(I: TOther): Boolean;
begin
  Result := I = oThree;
end;

var
  T: TTest;
  S: TStored;
begin
  T := TDerived.Create;
  if T.EnumInt <> 11 then
    Halt(1);
  T.EnumInt := 7;
  if T.FLast <> 107 then
    Halt(2);
  if T.IntEnum <> 22 then
    Halt(3);
  T.IntEnum := 7;
  if T.FLast <> 407 then
    Halt(4);
  if TDerived(T).Mixed <> 12 then
    Halt(5);
  TDerived(T).Mixed := 8;
  if T.FLast <> 408 then
    Halt(6);
  if T.Items['abc'] <> 31 then
    Halt(7);
  T.Items['abc'] := 9;
  if T.FLast <> 3109 then
    Halt(8);
  if TTest.ClassValue <> 32 then
    Halt(9);
  if T.Outside <> 20 + 300 mod 256 then
    Halt(10);
  T.Free;
  S := TStored.Create;
  if IsStoredProp(S, 'A') or not IsStoredProp(S, 'B') then
    Halt(11);
  if IsStoredProp(S, 'C') or not IsStoredProp(S, 'D') then
    Halt(12);
  S.Free;
  WriteLn('ok');
end.
