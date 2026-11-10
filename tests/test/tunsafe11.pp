{ An [Unsafe] local stays an uncounted reference when an anonymous function
  captures it (also after its routine has returned), when its routine is
  declared inline, when a nested routine assigns it, and in a generic
  routine; two attribute lists before it are both its own. Finalize of it
  releases the reference, as for an ordinary one. An alias declared absolute
  with the attribute is counted as the variable it names. The object counts
  its own references and is never freed, so each row is a count. }
program tunsafe11;

{$mode delphi}
{$modeswitch prefixedattributes}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences}

type
  IPing = interface
    ['{4D1E3F20-7A8B-4C9D-AE0F-1B2C3D4E5F62}']
    function Ping: LongInt;
  end;

  TCounted = class(TObject, IPing)
  public
    Refs: LongInt;
    function QueryInterface({$ifdef FPC_HAS_CONSTREF}constref{$else}const{$endif} aIID: TGUID; out aObj): LongInt; {$ifdef windows}stdcall{$else}cdecl{$endif};
    function _AddRef: LongInt; {$ifdef windows}stdcall{$else}cdecl{$endif};
    function _Release: LongInt; {$ifdef windows}stdcall{$else}cdecl{$endif};
    function Ping: LongInt;
  end;

  TMarkAttribute = class(TCustomAttribute)
    constructor Create;
  end;

  TProc0 = reference to procedure;

  TGen = class
    class function Hold<T>(const aValue: IPing): LongInt;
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

constructor TMarkAttribute.Create;
begin
end;

procedure Check(aRow, aExpected: LongInt);
begin
  if gObj.Refs <> aExpected then
    begin
      Writeln('row ', aRow, ': got ', gObj.Refs, ', expected ', aExpected);
      gFailed := True;
    end;
end;

function MakeCapturer: TProc0;
var
  [Unsafe] lLoose: IPing;
begin
  lLoose := gObj;
  Check(1, 0);
  Result :=
    procedure
    begin
      lLoose := gObj;
      Check(2, 0);
      if lLoose.Ping <> 42 then
        gFailed := True;
    end;
  Check(3, 0);
end;

procedure InlineHolder; inline;
var
  [Unsafe] lLoose: IPing;
begin
  lLoose := gObj;
  Check(4, 0);
end;

procedure NestedParent;
var
  [Unsafe] lLoose: IPing;

  procedure Inner;
  begin
    lLoose := gObj;
  end;

begin
  Inner;
  Check(5, 0);
end;

class function TGen.Hold<T>(const aValue: IPing): LongInt;
var
  [Unsafe] lLoose: IPing;
begin
  lLoose := aValue;
  Result := gObj.Refs;
end;

procedure FinalizeLocal;
var
  lKeep: IPing;
  [Unsafe] lLoose: IPing;
begin
  lKeep := gObj;
  lLoose := gObj;
  Check(6, 1);
  Finalize(lLoose);
  Check(7, 0);
  Pointer(lKeep) := nil;
end;

procedure TwoGroups;
var
  [TMark] [Unsafe] lLoose: IPing;
begin
  lLoose := gObj;
  Check(8, 0);
end;

procedure AbsoluteAlias;
var
  lStrong: IPing;
  [Unsafe] lAlias: IPing absolute lStrong;
begin
  lAlias := gObj;
  Check(9, 1);
  lStrong := nil;
  Check(10, 0);
end;

var
  gProc: TProc0;
  gKeep: IPing;
begin
  gObj := TCounted.Create;
  gProc := MakeCapturer();
  Check(11, 0);
  gProc();
  Check(12, 0);
  gProc := nil;
  Check(13, 0);
  InlineHolder;
  Check(14, 0);
  NestedParent;
  Check(15, 0);
  gKeep := gObj;
  if TGen.Hold<LongInt>(gKeep) <> 1 then
    gFailed := True;
  Check(16, 1);
  gKeep := nil;
  FinalizeLocal;
  Check(17, 0);
  TwoGroups;
  Check(18, 0);
  AbsoluteAlias;
  Check(19, 0);
  gObj.Free;
  if gFailed then
    Halt(1);
  Writeln('ok');
end.
