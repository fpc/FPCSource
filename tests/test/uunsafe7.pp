unit uunsafe7;

{ An interface whose object counts the references taken and released and is
  never freed, so that a release of a reference that was never counted is
  seen instead of touching freed memory. The program using this unit is
  finalized before it, so this unit's finalization sees whether the
  program's finalization released only what it had counted. }

{$mode delphi}

interface

type
  TCounter = class(TObject, IInterface)
  public
    Adds, Releases: LongInt;
    function QueryInterface({$ifdef FPC_HAS_CONSTREF}constref{$else}const{$endif} aIID: TGUID; out aObj): LongInt; {$ifdef windows}stdcall{$else}cdecl{$endif};
    function _AddRef: LongInt; {$ifdef windows}stdcall{$else}cdecl{$endif};
    function _Release: LongInt; {$ifdef windows}stdcall{$else}cdecl{$endif};
    function Held: LongInt;
  end;

var
  uCounter: TCounter;

implementation

function TCounter.QueryInterface({$ifdef FPC_HAS_CONSTREF}constref{$else}const{$endif} aIID: TGUID; out aObj): LongInt; {$ifdef windows}stdcall{$else}cdecl{$endif};
begin
  if GetInterface(aIID, aObj) then
    Result := 0
  else
    Result := LongInt($80004002);
end;

function TCounter._AddRef: LongInt; {$ifdef windows}stdcall{$else}cdecl{$endif};
begin
  Inc(Adds);
  Result := Adds - Releases;
end;

function TCounter._Release: LongInt; {$ifdef windows}stdcall{$else}cdecl{$endif};
begin
  Inc(Releases);
  Result := Adds - Releases;
end;

function TCounter.Held: LongInt;
begin
  Result := Adds - Releases;
end;

initialization
  uCounter := TCounter.Create;
finalization
  if uCounter.Held <> 0 then
    begin
      Writeln('finalization: ', uCounter.Adds, ' references taken, ', uCounter.Releases, ' released');
      ExitCode := 3;
    end;
  uCounter.Free;
end.
