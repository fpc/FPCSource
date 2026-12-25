{ %FAIL }
{ %SKIPCPU=jvm }
{ %EXPECTMSGS=3058 }
{ a subrange with the size of a PtrInt is no PtrInt: a NativeInt could give the
  variable a value outside of its range }
program tnativeintoverride3;

{$mode delphi}

type
  TRange = Low(PtrInt) div 2 .. High(PtrInt) div 2;

  TBase = class
    procedure Ref(var I: TRange); virtual;
  end;

  TChild = class(TBase)
    procedure Ref(var I: NativeInt); override;
  end;

procedure TBase.Ref(var I: TRange);
begin
end;

procedure TChild.Ref(var I: NativeInt);
begin
  I := High(NativeInt);
end;

begin
end.
