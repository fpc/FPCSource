{ %OPT=-O2 }
program tw40658;

{$mode objfpc}

uses
  Math;

type
  TTest = class
    a, b: Integer;
    procedure CheckMin;
    procedure CheckMax;
  end;

procedure TTest.CheckMin;
var
  m: Integer;
  q: array of array of Boolean;
begin
  m := Min(a, b);
  SetLength(q, m, m);
  if (m <> 12) or (Length(q) <> 12) or (Length(q[11]) <> 12) then
    Halt(1);
end;

procedure TTest.CheckMax;
var
  m: Integer;
  q: array of array of Boolean;
begin
  m := Max(a, b);
  SetLength(q, m, m);
  if (m <> 32) or (Length(q) <> 32) or (Length(q[31]) <> 32) then
    Halt(2);
end;

var
  t: TTest;
begin
  t := TTest.Create;
  t.a := 12;
  t.b := 32;
  t.CheckMin;
  t.CheckMax;
  t.Free;
end.
