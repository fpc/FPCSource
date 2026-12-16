{ A store into an [Unsafe] reference through Aligned, Unaligned or Volatile,
  and through an interface cast, counts nothing, as a plain store does; a
  local variable and a field alike. The object counts its own references
  and is never freed, so each row is a count. }
program tunsafe14;

{$mode delphi}
{$modeswitch prefixedattributes}

type
  IPing = interface
    ['{4D1E3F20-7A8B-4C9D-AE0F-1B2C3D4E5F63}']
    function Ping: LongInt;
  end;

  TCounted = class(TObject, IInterface, IPing)
  public
    Refs: LongInt;
    function QueryInterface({$ifdef FPC_HAS_CONSTREF}constref{$else}const{$endif} aIID: TGUID; out aObj): LongInt; {$ifdef windows}stdcall{$else}cdecl{$endif};
    function _AddRef: LongInt; {$ifdef windows}stdcall{$else}cdecl{$endif};
    function _Release: LongInt; {$ifdef windows}stdcall{$else}cdecl{$endif};
    function Ping: LongInt;
  end;

  THolder = class
  public
    [Unsafe] Loose: IPing;
    [Unsafe] Base: IInterface;
  end;

var
  gObj: TCounted;
  gFailed: Boolean = False;

function TCounted.QueryInterface({$ifdef FPC_HAS_CONSTREF}constref{$else}const{$endif} aIID: TGUID; out aObj): LongInt; {$ifdef windows}stdcall{$else}cdecl{$endif};
begin
  if GetInterface(aIID, aObj) then
    Result := 0
  else
    Result := LongInt($80004002);
end;

function TCounted._AddRef: LongInt; {$ifdef windows}stdcall{$else}cdecl{$endif};
begin
  Inc(Refs);
  Result := Refs;
end;

function TCounted._Release: LongInt; {$ifdef windows}stdcall{$else}cdecl{$endif};
begin
  Dec(Refs);
  Result := Refs;
end;

function TCounted.Ping: LongInt;
begin
  Result := 42;
end;

procedure Check(aRow, aExpected: LongInt);
begin
  if gObj.Refs <> aExpected then
    begin
      Writeln('row ', aRow, ': got ', gObj.Refs, ', expected ', aExpected);
      gFailed := True;
    end;
end;

procedure Locals;
var
  lKeep: IPing;
  [Unsafe] lLoose: IPing;
  [Unsafe] lBase: IInterface;
begin
  lKeep := gObj;
  Check(1, 1);
  Aligned(lLoose) := lKeep;
  Check(2, 1);
  Unaligned(lLoose) := nil;
  Check(3, 1);
  Volatile(lLoose) := lKeep;
  Check(4, 1);
  lBase := lKeep;
  IPing(lBase) := lKeep;
  Check(5, 1);
  IPing(lBase) := nil;
  Check(6, 1);
  lKeep := nil;
  Check(7, 0);
end;

procedure Fields;
var
  lKeep: IPing;
  lHolder: THolder;
begin
  lHolder := THolder.Create;
  lKeep := gObj;
  Aligned(lHolder.Loose) := lKeep;
  Volatile(lHolder.Loose) := lKeep;
  Check(8, 1);
  lHolder.Base := lKeep;
  IPing(lHolder.Base) := lKeep;
  Check(9, 1);
  IPing(lHolder.Base) := nil;
  Check(10, 1);
  lHolder.Free;
  Check(11, 1);
  lKeep := nil;
  Check(12, 0);
end;

begin
  gObj := TCounted.Create;
  Locals;
  Fields;
  gObj.Free;
  if gFailed then
    Halt(1);
  Writeln('ok');
end.
