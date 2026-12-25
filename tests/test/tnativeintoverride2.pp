{ %FAIL }
{ %SKIPCPU=jvm }
{ %EXPECTMSGS=3058 }
{ two methods of one class cannot override the same method }
program tnativeintoverride2;

{$mode delphi}

type
  TBase = class
    procedure Value(I: PtrInt); overload; virtual;
  end;

  TChild = class(TBase)
    procedure Value(I: PtrInt); overload; override;
    procedure Value(I: NativeInt); overload; override;
  end;

procedure TBase.Value(I: PtrInt);
begin
end;

procedure TChild.Value(I: PtrInt);
begin
end;

procedure TChild.Value(I: NativeInt);
begin
end;

begin
end.
