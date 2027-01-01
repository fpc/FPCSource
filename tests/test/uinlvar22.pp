{ finalized after uinlvar22a, which uses it: calls the function that uinlvar22a's initialization
  and finalization stored }
unit uinlvar22;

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
  FromInit, FromFinal: TFunc;
  Log: string;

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
  if not Assigned(FromInit) or (FromInit() <> 'init!') then
    Halt(11);
  if not Assigned(FromFinal) or (FromFinal() <> 'final!') then
    Halt(12);
  { the captured variables live as long as the functions; the main program's functions are gone,
    and it gave its own reference up when it ended }
  if Log <> '-main ' then
    Halt(13);
  FromFinal := nil;
  if Log <> '-main -final ' then
    Halt(14);
  FromInit := nil;
  if Log <> '-main -final -init ' then
    Halt(15);
  Writeln('ok');
end.
