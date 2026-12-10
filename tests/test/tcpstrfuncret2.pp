{ %skipcpu=jvm }
{ %opt=-Sew }
{ %norun }
program tcpstrfuncret2;

{ Calling the compiler-inserted fpc_AnsiStr_Check_CodePage helper for a
  function returning a string with an explicit non-placeholder code page
  (e.g. UTF8String or AnsiString(866)) must not emit Warning (6060)
  "Case statement does not handle all possible cases" from the inlined
  RTL helper TranslatePlaceholderCP. }

{$mode objfpc}
{$h+}
{$inline on}

type
  TString866 = type AnsiString(866);

function BuildUtf8: UTF8String;
begin
  SetLength(Result, 2);
  PByte(Pointer(Result))[0] := $41;
  PByte(Pointer(Result))[1] := $42;
end;

function BuildUtf8Inline: UTF8String; inline;
begin
  SetLength(Result, 2);
  PByte(Pointer(Result))[0] := $43;
  PByte(Pointer(Result))[1] := $44;
end;

function Build866: TString866;
begin
  SetLength(Result, 1);
  PByte(Pointer(Result))[0] := $45;
end;

function CallInlined: Integer;
var
  S: UTF8String;
begin
  S := BuildUtf8Inline;
  Result := Length(S);
end;

var
  U: UTF8String;
  A: TString866;
  N: Integer;
begin
  U := BuildUtf8;
  A := Build866;
  N := CallInlined;
  if (Length(U) <> 2) or (Length(A) <> 1) or (N <> 2) then
    Halt(1);
end.
