{ %FAIL }
{ %EXPECTMSGS=4057 }
{ Two non-generic overloads that match equally closely are ambiguous: the generic
  overload beside them is not taken instead. }
program timpfuncspez41;

{$mode delphi}
{$modeswitch implicitfunctionspecialization}

type
  IA = interface ['{4E5B0E0A-7C0D-4B55-9E0B-0F2C0C2A6D11}'] end;
  IB = interface ['{4E5B0E0A-7C0D-4B55-9E0B-0F2C0C2A6D12}'] end;
  TBoth = class(TInterfacedObject, IA, IB) end;

  TH = class
    class function X2(const a: IA): string; overload;
    class function X2(const a: IB): string; overload;
    class function X2<T>(const a: T): string; overload;
  end;

class function TH.X2(const a: IA): string; begin Result := 'plain IA'; end;
class function TH.X2(const a: IB): string; begin Result := 'plain IB'; end;
class function TH.X2<T>(const a: T): string; begin Result := 'generic'; end;

var
  lBoth: TBoth;
begin
  lBoth := TBoth.Create;
  Writeln(TH.X2(lBoth));
end.
