{ inline variables: what a declared name hides, and only until its block ends. A field of a
  with statement around the declaration is found first (the rows expect what Delphi 13.2
  gives) }
program tinlvar20;

{$mode delphi}
{$modeswitch inlinevars}

uses
  SysUtils;

type
  TRec = record
    X, Y, Z: Integer;
  end;

var
  failed: Boolean;
  R: TRec;

procedure Check(const aRow: string; aGot, aWant: Integer);
begin
  if aGot <> aWant then
    begin
      Writeln(aRow, ': ', aGot, ', expected ', aWant);
      failed := True;
    end;
end;

function OwnName: Integer;
begin
  begin
    var OwnName := 7;
    Check('the function''s name, in the block', OwnName, 7);
  end;
  OwnName := 5;
end;

procedure InRoutine;
var
  L: TRec;
begin
  L.X := 1;
  L.Y := 2;
  L.Z := 3;
  with L do
  begin
    var X := 100;
    X := X + 1;
    Check('routine, block in with', X, 2);
  end;
  Check('routine, after the block', L.X, 2);
  with L do
    for var Y := 10 to 10 do
      Check('routine, for var in with', Y, 2);
  with L do
    if L.Z = 3 then
      var Z := 300;
  Check('routine, single statement in with', L.Z, 3);
  { a with statement inside the block that declares the name }
  begin
    var Z := 300;
    with L do
      Check('routine, with in the block', Z, 3);
    Check('routine, after the with', Z, 300);
  end;
end;

{ a with statement between two lists that declare names }
procedure Nested;
var
  L: TRec;
begin
  L.X := 1;
  var A := 10;
  with L do
  begin
    var B := A + X;
    begin
      var C := B + 1;
      Check('three lists and a with', A + B + C + X, 34);
    end;
    var C := 'c';
    Check('the name of a list that has ended', Length(C), 1);
  end;
  Check('the outer list', A, 10);
end;

procedure UnitName;
begin
  begin
    var SysUtils := 5;
    Check('a unit''s name, in the block', SysUtils, 5);
  end;
  Check('a unit''s name, after it', SysUtils.StrToInt('6'), 6);
end;

begin
  failed := False;
  R.X := 1;
  R.Y := 2;
  R.Z := 3;
  with R do
  begin
    var X := 100;
    X := X + 1;
    Check('main, block in with', X, 2);
  end;
  Check('main, after the block', R.X, 2);
  InRoutine;
  Nested;
  UnitName;
  Check('the function''s name, after the block', OwnName, 5);
  if failed then
    Halt(1);
  Writeln('ok');
end.
