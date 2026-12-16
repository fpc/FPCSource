{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    Long-running fuzz loop. Usage: tlsfuzz [scenario|all] [iterations] [seed]; 0 iterations runs until stopped.
}
program tlsfuzz;

{$mode objfpc}{$H+}

uses
  SysUtils, FpTls.Types, utlsfuzz;

const
  Batch = 500;

var
  lFuzzer: TTLSFuzzer;
  lScenario: TTLSFuzzScenario;
  lSelected: set of TTLSFuzzScenario;
  lIterations, lDone, lFailed, I: Integer;
  lSeed: QWord;
  lName: String;
  lAlert: Byte;

begin
  lName:=LowerCase(ParamStr(1));
  if (lName='') or (lName='all') then
    lSelected:=[Low(TTLSFuzzScenario)..High(TTLSFuzzScenario)]
  else
    begin
    lSelected:=[];
    for lScenario in TTLSFuzzScenario do
      if TLSFuzzScenarioNames[lScenario]=lName then
        Include(lSelected,lScenario);
    if lSelected=[] then
      begin
      WriteLn('Unknown scenario ',lName);
      Halt(2);
      end;
    end;
  lIterations:=StrToIntDef(ParamStr(2),10000);
  lSeed:=StrToQWordDef(ParamStr(3),GetTickCount64);
  WriteLn('Seed ',lSeed);
  lFuzzer:=TTLSFuzzer.Create(lSeed);
  try
    lDone:=0;
    lFailed:=0;
    while (lIterations=0) or (lDone<lIterations) do
      begin
      for lScenario in lSelected do
        lFuzzer.Run(lScenario,Batch);
      Inc(lDone,Batch);
      WriteLn(lFuzzer.Cases,' cases, ',lFuzzer.Failures.Count,' failures');
      for I:=0 to lFuzzer.Failures.Count-1 do
        WriteLn(lFuzzer.Failures[I]);
      Inc(lFailed,lFuzzer.Failures.Count);
      lFuzzer.Failures.Clear;
      Flush(Output);
      end;
    WriteLn('Connection intact: ',lFuzzer.Passed);
    for lAlert:=Low(Byte) to High(Byte) do
      if lFuzzer.AlertCount[lAlert]>0 then
        WriteLn('Alert ',TLSAlertName(lAlert),': ',lFuzzer.AlertCount[lAlert]);
  finally
    lFuzzer.Free;
  end;
  if lFailed>0 then
    Halt(1);
end.
