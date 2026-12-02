{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2026 by the Free Pascal development team

    Reports the line coverage of the files in a source directory by a test program.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
program coverage;

{$mode objfpc}{$H+}

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Classes, FpCoverage, FpDwarfCoverage;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, Classes, FpCoverage, FpDwarfCoverage;
{$ENDIF FPC_DOTTEDUNITS}

const
  MaxTestOutput = 3000;

// Writes the command line syntax.
procedure Usage;

begin
  Writeln('Usage: ', ExtractFileName(ParamStr(0)), ' [options] <test program> [test program arguments]');
  Writeln('  --source=DIR      directory with the sources to report on (default: src)');
  Writeln('  --objdump=PATH    objdump executable (default: objdump)');
  Writeln('  --valgrind=PATH   valgrind executable (default: valgrind)');
  Writeln('  --dwarf           read the DWARF line table directly instead of running objdump');
  Halt(2);
end;


var
  lCoverage: TLineCoverage;
  lReport: TStringList;
  lSource, lObjdump, lValgrind, lOption: String;
  lDwarf, lPassed: Boolean;
  lIndex: Integer;

begin
  lSource := '';
  lObjdump := '';
  lValgrind := '';
  lDwarf := False;
  lIndex := 1;
  while (lIndex <= ParamCount) and (Copy(ParamStr(lIndex), 1, 2) = '--') do
    begin
    lOption := ParamStr(lIndex);
    if Copy(lOption, 1, 9) = '--source=' then
      lSource := Copy(lOption, 10, Length(lOption))
    else if Copy(lOption, 1, 10) = '--objdump=' then
      lObjdump := Copy(lOption, 11, Length(lOption))
    else if Copy(lOption, 1, 11) = '--valgrind=' then
      lValgrind := Copy(lOption, 12, Length(lOption))
    else if lOption = '--dwarf' then
      lDwarf := True
    else
      Usage;
    Inc(lIndex);
    end;
  if lIndex > ParamCount then
    Usage;
  if lDwarf then
    lCoverage := TDwarfLineCoverage.Create
  else
    lCoverage := TLineCoverage.Create;
  lReport := TStringList.Create;
  try
    lCoverage.TestProgram := ParamStr(lIndex);
    while lIndex < ParamCount do
      begin
      Inc(lIndex);
      lCoverage.Arguments.Add(ParamStr(lIndex));
      end;
    if lSource <> '' then
      lCoverage.SourceDir := lSource;
    if lObjdump <> '' then
      lCoverage.ObjdumpPath := lObjdump;
    if lValgrind <> '' then
      lCoverage.ValgrindPath := lValgrind;
    try
      lPassed := lCoverage.Execute;
    except
      on E: ECoverage do
        begin
        Writeln(StdErr, E.Message);
        Halt(2);
        end;
    end;
    if Length(lCoverage.TestOutput) > MaxTestOutput then
      Write(Copy(lCoverage.TestOutput, Length(lCoverage.TestOutput) - MaxTestOutput + 1, MaxTestOutput))
    else
      Write(lCoverage.TestOutput);
    lCoverage.WriteReport(lReport);
    for lOption in lReport do
      Writeln(lOption);
    if not lPassed then
      ExitCode := 1;
  finally
    lReport.Free;
    lCoverage.Free;
  end;
end.
