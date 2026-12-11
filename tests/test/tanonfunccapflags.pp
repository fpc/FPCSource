{ %OPT=-O3 }
{ a captured variable assigned from itself: the node that replaces its load keeps the load's
  write and modify flags, or the common subexpression pass reads it into a temp and the assignment is lost }
program tanonfunccapflags;

{$mode delphi}
{$modeswitch functionreferences}
{$modeswitch anonymousfunctions}

type
  TProcRef = reference to procedure;

var
  G: Integer;
  gWrong: Integer = 0;

procedure Row(const aName: string; aGot, aWant: Integer);
begin
  WriteLn(aName, ': got ', aGot, ' expected ', aWant);
  if aGot <> aWant then
    Inc(gWrong);
end;

procedure Bump;
begin
  Inc(G, 3);
end;

procedure NoCallBetween;
var
  lX: Integer;
  lP: TProcRef;
begin
  lX := 0;
  G := 166;
  lP := procedure
        begin
          lX := G;
          lX := G - lX;
        end;
  lP();
  Row('no call between', lX, 0);
end;

procedure CallBetween;
var
  lX: Integer;
  lP: TProcRef;
begin
  lX := 0;
  G := 166;
  lP := procedure
        begin
          lX := G;
          Bump;
          lX := G - lX;
        end;
  lP();
  Row('call between', lX, 3);
end;

procedure AddForm;
var
  lX: Integer;
  lP: TProcRef;
begin
  lX := 0;
  G := 166;
  lP := procedure
        begin
          lX := G;
          Bump;
          lX := G + lX;
        end;
  lP();
  Row('add', lX, 335);
end;

procedure SubOther;
var
  lX: Integer;
  lP: TProcRef;
begin
  lX := 0;
  G := 166;
  lP := procedure
        begin
          lX := G;
          Bump;
          lX := lX - G;
        end;
  lP();
  Row('lX - G', lX, -3);
end;

procedure NotCaptured;
var
  lX: Integer;
begin
  G := 166;
  lX := G;
  Bump;
  lX := G - lX;
  Row('not captured', lX, 3);
end;

procedure SecondUse;
var
  lX: Integer;
  lY: Integer;
  lP: TProcRef;
begin
  lX := 0;
  lY := 0;
  G := 166;
  lP := procedure
        begin
          lX := G;
          Bump;
          lY := G - lX;
        end;
  lP();
  Row('into another var', lY, 3);
  Row('into another var, lX', lX, 166);
end;

type
  TBox = class
    X: Integer;
    procedure SelfSub;
  end;

{ the same statements on a field, without any capture }
procedure TBox.SelfSub;
begin
  X := G;
  Bump;
  X := G - X;
end;

procedure FieldForm;
var
  lBox: TBox;
begin
  lBox := TBox.Create;
  G := 166;
  lBox.SelfSub;
  Row('field of an object', lBox.X, 3);
  lBox.Free;
end;

procedure ThroughPointer(aP: PInteger);
begin
  aP^ := G;
  Bump;
  aP^ := G - aP^;
end;

procedure PointerForm;
var
  lX: Integer;
begin
  G := 166;
  ThroughPointer(@lX);
  Row('through a pointer', lX, 3);
end;

procedure InEnclosing;
var
  lX: Integer;
  lP: TProcRef;
begin
  lX := 0;
  lP := procedure
        begin
          Inc(lX, 1000);
        end;
  G := 166;
  lX := G;
  Bump;
  lX := G - lX;
  Row('in the enclosing routine', lX, 3);
  lP();
  Row('in the enclosing routine, after the call', lX, 1003);
end;

begin
  NoCallBetween;
  CallBetween;
  AddForm;
  SubOther;
  NotCaptured;
  SecondUse;
  FieldForm;
  PointerForm;
  InEnclosing;
  Halt(gWrong);
end.
