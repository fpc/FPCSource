{ %OPT=-Sh -Fcutf8 }
program testyaml;

{$mode objfpc}{$H+}

uses
  ConsoleTestRunner, utyamlparser, fpyaml.data, fpyaml.scanner, utyamlscanner, fpyaml.types, utyamldata, fpyaml.parser, fpyaml.json,
  fpyaml.strings, fpyaml.events, fpyaml.writer, utyamlwriter, utyamllimits, utyamlmerge, utyamlyaml11, utyamlpath;


var
  Application : TTestRunner;
begin
  DefaultFormat:=fPlain;
  DefaultRunAllTests:=True;
  Application:=TTestRunner.Create(nil);
  Application.Initialize;
  Application.Run;
  Application.Free;
end.

