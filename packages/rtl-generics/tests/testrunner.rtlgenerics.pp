{ %CONFIGFILE=fpcunit-console-defaults.ini testdefaults.ini }
{ %SKIPTARGET=embedded,nativent,msdos,win16,macos,palmos }

program testrunner.rtlgenerics;

{$mode objfpc}{$H+}

uses
  {$ifdef unix}cthreads,{$endif}
  consoletestrunner,
  tests.generics.bugs,
  tests.generics.hashmaps,
  tests.generics.arrayhelper,
  tests.generics.trees,
  tests.generics.stdcollections,
  tests.generics.sets,
  tests.generics.queue,
  tests.generics.stack,
  tests.generics.threadedqueue,
  tests.generics.dictionary,
  tests.generics.dictionary2,
  tests.generics.objectdictionary
  ;

var
  Application: TTestRunner;

begin
  DefaultFormat:=fPlain;
  DefaultRunAllTests:=True;
  Application := TTestRunner.Create(nil);
  Application.Initialize;
  Application.Title := 'RTL-Generics unit tests';
  Application.Run;
  Application.Free;
{$IFDEF WINDOWS}  
{$IFDEF WAIT_FOR_ENTER}
  WriteLn('Press enter...');
  ReadLn;
{$ENDIF}
{$ENDIF}
end.
