{ inline variables together with statement expressions (if-, case- and try-expressions): one
  as the initial value of a variable, inferred and typed, and of a constant, as the bounds
  of a for loop and in a single-statement declaration; with managed values; with an
  anonymous function that declares inline variables of its own inside a branch; inside an
  exception handler }
program tinlvar7;

{$mode delphi}
{$modeswitch inlinevars}

uses
  SysUtils;

type
  TProc = reference to procedure;

  TLog = class(TInterfacedObject)
    FName: string;
    constructor Create(const aName: string);
    destructor Destroy; override;
  end;

var
  Log: string;
  GI: Integer = 5;

procedure Add(const aText: string);
begin
  Log := Log + aText + ' ';
end;

procedure Check(const aExpected: string; aCode: Integer);
begin
  if Log <> aExpected then
    begin
      Writeln('check ', aCode, ' failed: got "', Log, '", expected "', aExpected, '"');
      Halt(aCode);
    end;
  Log := '';
end;

constructor TLog.Create(const aName: string);
begin
  inherited Create;
  FName := aName;
  Add('+' + aName);
end;

destructor TLog.Destroy;
begin
  Add('-' + FName);
  inherited;
end;

function Raises: Integer;
begin
  raise Exception.Create('x');
end;

procedure Values;
begin
  var A := if GI > 3 then 1 else 2;
  var B := if GI > 3 then 'abc' else 'de';
  { the mode's string, as a string constant on its own gives: not the constants' char array }
  if TypeInfo(B) <> TypeInfo(string) then
    Add('B is no string');
  const C = if GI > 3 then 10 else 20;
  var D: Int64 := if GI > 3 then 1 else 2;
  var F := if GI > 3 then GI else 0;
  var N := 0;
  for var I := (if GI > 3 then 1 else 2) to (if GI > 3 then 3 else 4) do
    Inc(N, I);
  if GI > 3 then
    var G := if GI > 4 then 'single' else 'no';
  var H := case GI of 1: 10; 5: 50; else 0; end;
  var K := try Raises except on E: Exception do -1 else -2 end;
  var L := 1;
  var M := try Raises except on E: Exception do L + 1 else 0 end;
  Add(Format('%d %s %d %d %d %d %d %d %d', [A, B, C, D, F, N, H, K, M]));
end;

procedure Managed;
begin
  begin
    var A: IInterface := if GI > 3 then TLog.Create('a') else TLog.Create('b');
    Add('in');
  end;
  Add('out');
  begin
    var M: IInterface := TLog.Create('m');
    var R := try Raises except on E: Exception do 7 else 8 end;
    Add('r' + IntToStr(R));
  end;
  Add('out');
end;

procedure Closures;
begin
  var P: TProc := if GI > 3 then
    procedure
    begin
      var Z := 'z';
      var Y: IInterface := TLog.Create('y');
      Add(Z);
    end
  else
    nil;
  var After := 'after';
  if Assigned(P) then
    P
  else
    Add('nil');
  Add(After);
end;

procedure Handler;
begin
  try
    raise Exception.Create('outer');
  except
    on E: Exception do
      begin
        var H := if GI > 3 then E.Message else 'none';
        var K: IInterface := TLog.Create('k');
        Add(H);
      end;
  end;
end;

begin
  Values;
  Check('1 abc 10 1 5 6 50 -1 2 ', 1);
  Managed;
  Check('+a in -a out +m r7 -m out ', 2);
  Closures;
  Check('+y z -y after ', 3);
  Handler;
  Check('+k outer -k ', 4);
  { and in the main block, where an inline variable is static }
  var MA := if GI > 3 then 'main' else 'no';
  Add(MA);
  Check('main ', 5);
  { the other branches }
  GI := 1;
  Values;
  Check('2 de 20 2 0 9 10 -1 2 ', 6);
  Managed;
  Check('+b in -b out +m r7 -m out ', 7);
  Closures;
  Check('nil after ', 8);
  Handler;
  Check('+k none -k ', 9);
  Writeln('ok');
end.
