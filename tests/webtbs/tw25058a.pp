{ %OPT=-Sew }
{ %NORUN }

{ no warning for published sections in classes that already have RTTI }
program tw25058a;

{$mode objfpc}

type
  {$M+}
  TBase = class
  end;
  {$M-}

  TChild = class(TBase)
  private
    FValue: Integer;
  published
    property Value: Integer read FValue write FValue;
  end;

  {$M+}
  TWithM = class
  private
    FValue: Integer;
  published
    property Value: Integer read FValue write FValue;
  end;
  {$M-}

begin
end.
