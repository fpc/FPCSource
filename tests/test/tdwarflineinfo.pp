{ %opt=-O- -gw3 }
{ %target=linux,win32,win64 }

program tdwarflineinfo;
{$mode objfpc}{$H+}

uses
  dwarfinforeader, dwarflinereader, udwarfhelper, udwarflinehelper, SysUtils;

const
  PROG_NAME='tdwarflineinfo.pp';
  //UNIT_NAME='.pp';
  HAS_DWARF_CPP: boolean = True;

var
  Dummy1: integer;

const S_Test1 = {$I %LINENUM%} + 2; // the begin line
Procedure Test1;
begin
  inc(Dummy1);
  if Dummy1 > 1 then
    inc(Dummy1);
end;
const E_Test1 = {$I %LINENUM%} - 1;

const S_Test2 = {$I %LINENUM%} + 4; // the begin line
Procedure Test2;
var
  s: string;
begin
  inc(Dummy1);
  s := IntToHex(Dummy1);
  if Dummy1 > 1 then
    inc(Dummy1);
end;
const E_Test2 = {$I %LINENUM%} - 1;

procedure CheckNoBackwardLines(AName: String; ALines: TLineNumArray);
var
  i: integer;
begin
  for i := 1 to high(ALines) do begin
    if ALines[i-1] > ALines[i] then begin
      writeln('all lines where in one block for '+AName);
      halt(1);
    end;
  end;
end;

procedure CheckLinesBetween(AName: String; ALines: TLineNumArray; AStart, AnEnd: Integer);
var
  i: integer;
begin
  for i := 0 to high(ALines) do begin
    if ((ALines[i] < AStart) or (ALines[i] > AnEnd))
       and (ALines[i] <> 0)
    then begin
      writeln('Line outside range for '+AName);
      halt(1);
    end;
  end;
end;

procedure Check(AName: string; AFwrdOnly: boolean; AStart, AnEnd: Integer);
var
  l: TLineNumArray;
begin
  l := GetLinesForProc(AName);
  if AFwrdOnly then
    CheckNoBackwardLines(AName, l);
  if AStart > 0 then
    CheckLinesBetween(AName, l, AStart, AnEnd);
end;

begin
  Test1; // force into exe
  Test2; // force into exe
  PrepareForUnit(PROG_NAME);
  Check('Test1', True,  S_Test1, E_Test1);
  Check('Test2', False, S_Test2, E_Test2);
end.

