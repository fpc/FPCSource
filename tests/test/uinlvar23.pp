{ the end of tinlvar23 and tinlvar24: their inline variables are released when the main program is
  left, however it is left. The exit code is 42 then }
unit uinlvar23;

{$mode delphi}
{$modeswitch functionreferences}

interface

type
  TFunc = reference to function: string;

  TLog = class(TInterfacedObject)
    Name: string;
    constructor Create(const aName: string);
    destructor Destroy; override;
  end;

var
  Expected, Log: string;

implementation

constructor TLog.Create(const aName: string);
begin
  inherited Create;
  Name := aName;
end;

destructor TLog.Destroy;
begin
  Log := Log + '-' + Name + ' ';
  inherited Destroy;
end;

initialization
finalization
  if Log = Expected then
    Halt(42);
  Writeln('got ', Log, ', expected ', Expected);
  Halt(1);
end.