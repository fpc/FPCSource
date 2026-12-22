{ inline variables in a unit's initialization and finalization, for tinlvar3 }
unit uinlvar3;

{$mode delphi}
{$modeswitch inlinevars}

interface

var
  InitLog: string;

implementation

uses
  SysUtils, uinlvar3b;

type
  TLog = class(TInterfacedObject)
    destructor Destroy; override;
  end;

  TFinLog = class(TInterfacedObject)
    FName: string;
    constructor Create(const aName: string);
    destructor Destroy; override;
  end;

destructor TLog.Destroy;
begin
  InitLog := InitLog + 'destroyed ';
  inherited;
end;

constructor TFinLog.Create(const aName: string);
begin
  inherited Create;
  FName := aName;
end;

destructor TFinLog.Destroy;
begin
  FinLog := FinLog + FName + ' ';
  inherited;
end;

initialization
  begin
    var X: IInterface := TLog.Create;
    InitLog := InitLog + 'init ';
  end;
  var N := 41;
  InitLog := InitLog + IntToStr(N + 1) + ' ';
finalization
  var F := 1;
  if F <> 1 then
    Halt(2);
  var S: string := 'fin' + IntToStr(F);
  if S <> 'fin1' then
    Halt(3);
  begin
    var B: IInterface := TFinLog.Create('block');
  end;
  if FinLog <> 'block ' then
    Halt(4);
  { released at the end of this section: uinlvar3b, finalized after this unit, checks it }
  var E: IInterface := TFinLog.Create('end');
end.
