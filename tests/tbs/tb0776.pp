{ compiler generated call-throughs must call the correct routine if the name of
  its unit/program is hidden by another symbol (Delphi mode) }
program tb0776;

{$mode delphi}

type
  TFoo = class
    procedure Foo; virtual; abstract;
  end;

  TProcOfObject = procedure of object;

var
  { hides the unit System }
  System: longint;
  called: longint;

procedure impl(x: longint); public name 'tb0776_impl';
  begin
    called:=x;
  end;

{ hides the program, the external redirect (and on Darwin the main routine)
  calls a routine of the program }
procedure tb0776(x: longint); forward;

procedure tb0776(x: longint); external name 'tb0776_impl';

{ must not be called by the stub of the abstract method instead of
  System.AbstractError }
procedure AbstractError;
  begin
    writeln('wrong AbstractError called');
    halt(2);
  end;

procedure handler;
  begin
    writeln('ok');
    halt(0);
  end;

var
  m: TMethod;
begin
  tb0776(5);
  if called<>5 then
    halt(1);
  System:=1;
  AbstractErrorProc:=@handler;
  { call the stub (see also tw24536) }
  m.Code:=@TFoo.Foo;
  m.Data:=TFoo.Create;
  TProcOfObject(m)();
  halt(3);
end.
