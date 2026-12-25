{ %CPU=i386,x86_64 }
{ %OPT=-gl -O2 }

{ a load that the peephole optimizer moves in front of a comparison belongs to
  the line of the comparison }

{$mode objfpc}{$H+}

uses
  SysUtils;

type
  PRec = ^TRec;
  TRec = record
    l: longint;
    b: byte;
    s: shortint;
  end;

var
  Sum: longint;
  Last: PRec;
  Failed: boolean;

const
  LineLong = {$I %LINENUM%} + 4;

procedure TestLong(p: PRec);
begin
  if p^.l > 2 then
    exit;
  Sum := p^.l;
  Last := p;
end;

const
  LineByte = {$I %LINENUM%} + 4;

procedure TestByte(p: PRec);
begin
  if p^.b > 2 then
    exit;
  Sum := p^.b;
  Last := p;
end;

const
  LineShort = {$I %LINENUM%} + 4;

procedure TestShort(p: PRec);
begin
  if p^.s > 2 then
    exit;
  Sum := p^.s;
  Last := p;
end;

type
  TTest = procedure(p: PRec);

procedure Check(const Name: string; Test: TTest; Line: longint);
var
  s: string;
begin
  s := 'no exception';
  try
    Test(nil);
  except
    on EAccessViolation do
      { it expects return addresses, which are behind their instruction }
      s := BackTraceStrFunc(CodePointer(PtrUInt(ExceptAddr) + 1));
  end;
  if Pos(' line ' + IntToStr(Line) + ' ', s) = 0 then
    begin
      WriteLn(Name, ': line ', Line, ' expected, got: ', s);
      Failed := True;
    end;
end;

begin
  Check('longint', @TestLong, LineLong);
  Check('byte', @TestByte, LineByte);
  Check('shortint', @TestShort, LineShort);
  if Failed then
    Halt(1);
  WriteLn('ok');
end.
