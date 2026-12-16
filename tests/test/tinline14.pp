{ %opt=-gl -gw3 -O- }
{ %target=linux,win32,win64 }

program tinline14;

{$mode objfpc}{$H+}
{$inline on}

uses
  SysUtils;

var
  GInput: LongInt;

function IsPositive(X: LongInt): Boolean; inline;
begin
  Result := X > 0;
end;

{ the lines of begin, if and end of Compute: the declarations of LINE_BEGIN
  and LINE_END must stay directly in front of and directly after Compute }
const
  LINE_BEGIN = {$I %LINENUM%} + 2;
function Compute(Fallback: LongInt): LongInt;
begin
  if IsPositive(GInput) then
    Result := Fallback + 1
  else
    Result := Fallback;
end;
const LINE_END = {$I %LINENUM%} - 1;
      LINE_IF  = LINE_BEGIN + 1;

var
  Base, Addr: PtrUInt;
  Offset, Line, PrevLine: LongInt;
  FuncName, SrcName: shortstring;
  SeqStr: AnsiString;
  SawAny, InBody, SawIf, SawEnd, JumpedBackToBegin: Boolean;
begin
  GInput := 42;
  if Compute(10) <> 11 then
    Halt(2);

  Base := PtrUInt(@Compute);
  PrevLine := -1;
  SeqStr := '';
  SawAny := False;
  InBody := False;
  SawIf := False;
  SawEnd := False;
  JumpedBackToBegin := False;

  for Offset := 0 to 511 do
  begin
    Addr := Base + PtrUInt(Offset);
    FuncName := '';
    SrcName := '';
    Line := 0;
    if not GetLineInfo(Addr, FuncName, SrcName, Line) then
    begin
      if SawEnd then
        Break;
      Continue;
    end;

    if (LowerCase(ExtractFileName(string(SrcName))) <> 'tinline14.pp') or
       (Line < LINE_BEGIN) or (Line > LINE_END) then
    begin
      if SawAny and (Line > LINE_END) then
        Break;
      Continue;
    end;

    SawAny := True;
    if Line <> PrevLine then
    begin
      if SeqStr <> '' then
        SeqStr := SeqStr + ' -> ';
      SeqStr := SeqStr + IntToStr(Line);
      PrevLine := Line;
    end;

    if Line = LINE_IF then
      SawIf := True;
    if Line > LINE_BEGIN then
      InBody := True
    else if InBody and (Line = LINE_BEGIN) then
      JumpedBackToBegin := True;
    if Line = LINE_END then
      SawEnd := True;
  end;

  WriteLn('Line sequence in Compute: ', SeqStr);

  if (not SawIf) or (not SawEnd) then
  begin
    WriteLn('FAIL: incomplete line info scan (SawIf=', SawIf, ', SawEnd=', SawEnd, ')');
    Halt(3);
  end;

  if JumpedBackToBegin then
  begin
    WriteLn('FAIL: DWARF line table jumped back to begin line ', LINE_BEGIN, ' after entering body');
    Halt(1);
  end;

  WriteLn('ok');
end.
