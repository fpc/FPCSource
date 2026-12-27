{ %OPT=-Sc }
program testpassrc;

{$mode objfpc}{$H+}

uses
{$IFDEF UNIX}
  cwstring,
{$ENDIF}
  //MemCheck,
  Classes, consoletestrunner, tcscanner,  tctypeparser, tcstatements,
  tcbaseparser, tcmoduleparser, tconstparser, tcvarparser, tcclasstype,
  tcexprparser, tcprocfunc, tcpassrcutil, TCGenerics, paswrite, tcPasWriteStatements,
  TCResolver, TCResolveGenerics, TCResolveMultiErrors, tcpasdfa, tcpascfg,
  TCUseAnalyzer, tcnativeresolver;

type

  { TLazTestRunner }

  TMyTestRunner = class(TTestRunner)
  protected
  // override the protected methods of TTestRunner to customize its behavior
  end;

var
  Application: TMyTestRunner;

begin
  Application := TMyTestRunner.Create(nil);
  DefaultFormat:=fplain;
  DefaultRunAllTests:=True;
  Application.Initialize;
  Application.Run;
  Application.Free;
end.
