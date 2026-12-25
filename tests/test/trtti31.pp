{ SetMethodProp sets a method property the same way whether its setter declares
  the parameter as const or by value }
program trtti31;

{$mode objfpc}
{$M+}

uses
  SysUtils, TypInfo;

type
  TEvent = procedure(aValue: LongInt) of object;

  TThing = class
  private
    FByValue, FByConst: TEvent;
    FIndexed: array[0..1] of TEvent;
    function GetIndexed(aIndex: LongInt): TEvent;
    procedure SetByValue(aEvent: TEvent);
    procedure SetByConst(const aEvent: TEvent);
    procedure SetIndexed(aIndex: LongInt; const aEvent: TEvent);
  published
    property OnByValue: TEvent read FByValue write SetByValue;
    property OnByConst: TEvent read FByConst write SetByConst;
    property OnIndexed: TEvent index 1 read GetIndexed write SetIndexed;
  end;

  THost = class
  public
    Sum: LongInt;
    procedure Fired(aValue: LongInt);
  end;

  TPlainProc = procedure(aValue: LongInt);
  { the same routine, seen with and without const }
  TTakesValue = function(aProc: TPlainProc): CodePointer;
  TTakesConst = function(const aProc: TPlainProc): CodePointer;

var
  Failures: LongInt = 0;


function TThing.GetIndexed(aIndex: LongInt): TEvent;

begin
  Result:=FIndexed[aIndex];
end;


procedure TThing.SetByValue(aEvent: TEvent);

begin
  FByValue:=aEvent;
end;


procedure TThing.SetByConst(const aEvent: TEvent);

begin
  FByConst:=aEvent;
end;


procedure TThing.SetIndexed(aIndex: LongInt; const aEvent: TEvent);

begin
  FIndexed[aIndex]:=aEvent;
end;


procedure THost.Fired(aValue: LongInt);

begin
  Inc(Sum,aValue);
end;


procedure Fail(const aText: string);

begin
  writeln(aText);
  Inc(Failures);
end;


procedure Test(aHost: THost; const aName: string);

var
  lThing: TThing;
  lSet, lGot: TMethod;
  lSum: LongInt;

begin
  lThing:=TThing.Create;
  try
    lSet.Code:=@THost.Fired;
    lSet.Data:=aHost;
    SetMethodProp(lThing,aName,lSet);
    lGot:=GetMethodProp(lThing,aName);
    if (lGot.Code<>lSet.Code) or (lGot.Data<>lSet.Data) then
      Fail(aName+': another method')
    else
      begin
        lSum:=aHost.Sum;
        TEvent(lGot)(3);
        if aHost.Sum<>lSum+3 then
          Fail(aName+': the call');
      end;
    lSet.Code:=nil;
    lSet.Data:=nil;
    SetMethodProp(lThing,aName,lSet);
    lGot:=GetMethodProp(lThing,aName);
    if (lGot.Code<>nil) or (lGot.Data<>nil) then
      Fail(aName+': still set');
  except
    on E: Exception do
      Fail(aName+': '+E.ClassName);
  end;
  lThing.Free;
end;


procedure Plain(aValue: LongInt);

begin
end;


function TakesConst(const aProc: TPlainProc): CodePointer;

begin
  Result:=CodePointer(aProc);
end;


var
  lHost: THost;
  lConst: TTakesConst;

begin
  lHost:=THost.Create;
  Test(lHost,'OnByValue');
  Test(lHost,'OnByConst');
  Test(lHost,'OnIndexed');
  lHost.Free;
  { const does not change how a procedural variable is passed }
  lConst:=@TakesConst;
  if TTakesValue(lConst)(@Plain)<>CodePointer(@Plain) then
    Fail('const and value differ');
  if Failures<>0 then
    Halt(1);
  writeln('ok');
end.
