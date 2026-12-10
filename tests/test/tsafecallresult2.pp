{ %TARGET=win32,win64,wince,linux }
{ %SKIPCPU=xtensa,sparc,sparc64 }
program tsafecallresult2;

{$mode objfpc}{$H+}

{ A Variant result, as tsafecallresult1 checks the other managed results: the
  callee writes its result into the slot it is given without releasing what
  the slot held, as code in another language can. The caller must not leak
  that value. }

uses
  SysUtils, Variants;

type
  TCounted = class(TInterfacedObject)
  end;

var
  Target: TCounted;
  TargetIntf, TargetKeep: IUnknown;

function RawVar(out ret: TVarData): HRESULT; {$ifdef windows}stdcall{$else}cdecl{$endif}; [public, alias: '_TSAFECALLRESULT2_VAR'];
var
  tmp: IUnknown;
begin
  FillChar(ret,sizeof(ret),0);
  ret.vtype:=varunknown;
  tmp:=TargetIntf;
  ret.vunknown:=pointer(tmp);
  pointer(tmp):=nil;
  RawVar:=0;
end;

function GetVar: Variant; safecall; external name '_TSAFECALLRESULT2_VAR';

procedure Check(got, want: longint; code: longint);
begin
  if got<>want then
    begin
      writeln('check ',code,': ',got,', expected ',want);
      halt(code);
    end;
end;

procedure IntoLocalTwice;
var
  v: Variant;
begin
  v:=GetVar;
  v:=GetVar;
  v:=Unassigned;
end;

procedure UsedInExpressions;
var
  i: longint;
begin
  for i:=1 to 2 do
    if VarIsEmpty(GetVar) then
      halt(20);
end;

var
  base: longint;
begin
  Target:=TCounted.Create;
  TargetIntf:=Target;
  TargetKeep:=TargetIntf;
  base:=Target.RefCount;
  IntoLocalTwice;
  Check(Target.RefCount,base,1);
  base:=Target.RefCount;
  UsedInExpressions;
  Check(Target.RefCount,base,2);
  writeln('ok');
end.
