{ inline variables under {$implicitexceptions off}, which leaves out the frame that finalizes a
  routine's own managed locals: a managed inline variable is finalized at the end of its block
  as by an explicit try..finally, which stays }
program tinlvar8;

{$mode objfpc}
{$modeswitch inlinevars}
{$implicitexceptions off}

uses
  SysUtils;

type
  TObj = class(TInterfacedObject)
    constructor Create;
    destructor Destroy; override;
  end;

var
  Live: Integer;

constructor TObj.Create;
begin
  inherited Create;
  Inc(Live);
end;

destructor TObj.Destroy;
begin
  Dec(Live);
  inherited Destroy;
end;

procedure RaiseOrdinary;
var
  I: IInterface;
begin
  I := TObj.Create;
  raise Exception.Create('ordinary');
end;

procedure RaiseInline;
begin
  var I: IInterface := TObj.Create;
  raise Exception.Create('inline');
end;

procedure BlockEnd;
begin
  begin
    var I: IInterface := TObj.Create;
    if Live <> 1 then
      Halt(1);
  end;
  { a normal block end releases }
  if Live <> 0 then
    Halt(2);
end;

procedure LeftByBreak;
var
  K: Integer;
begin
  for K := 1 to 1 do
    begin
      var I: IInterface := TObj.Create;
      Break;
    end;
  if Live <> 0 then
    Halt(3);
end;

procedure Repeated;
var
  K: Integer;
begin
  for K := 1 to 3 do
    begin
      var I: IInterface := TObj.Create;
      { each execution of the declaration releases the previous value at the latest }
      if Live <> 1 then
        Halt(5);
    end;
  if Live <> 0 then
    Halt(6);
end;

procedure BranchBlock(aCond: Boolean);
begin
  if aCond then
    begin
      var I: IInterface := TObj.Create;
    end;
  if Live <> 0 then
    Halt(7);
end;

procedure ForVarIn;
var
  A: array[0..1] of IInterface;
begin
  A[0] := TObj.Create;
  A[1] := TObj.Create;
  for var X in A do
    if Live <> 2 then
      Halt(8);
  A[0] := nil;
  A[1] := nil;
  { the loop variable holds no reference after the loop }
  if Live <> 0 then
    Halt(9);
end;

var
  AfterOrdinary, AfterInline: Integer;
begin
  BlockEnd;
  LeftByBreak;
  if Live <> 0 then
    Halt(4);
  Repeated;
  BranchBlock(True);
  ForVarIn;
  { after an exception an ordinary managed local is still live under this switch }
  Live := 0;
  try
    RaiseOrdinary;
  except
  end;
  AfterOrdinary := Live;
  Live := 0;
  try
    RaiseInline;
  except
  end;
  AfterInline := Live;
  if (AfterInline <> 0) or (AfterOrdinary <> 1) then
    Halt(10);
  Writeln('ok');
end.
