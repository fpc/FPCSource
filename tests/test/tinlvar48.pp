{ mode ObjFPC: the names an inline variable in or around a with statement can have. Only one of a
  visible member of a with statement around the declaration is refused (tinlvarf44 to 47) }
program tinlvar48;

{$mode objfpc}
{$modeswitch inlinevars}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences}

uses
  uinlvar48;

type
  TProc = reference to procedure;

  TRec = record
    Count: longint;
  end;

procedure Check(aGot, aWant, aCode: longint);
begin
  if aGot <> aWant then
    begin
      Writeln('check ', aCode, ': ', aGot, ', expected ', aWant);
      Halt(aCode);
    end;
end;

procedure OtherName;
var
  r: TRec;
begin
  r.Count := 5;
  with r do
  begin
    var N := Count + 1;
    Count := N * 2;
    Check(N, 6, 1);
  end;
  Check(r.Count, 12, 2);
end;

{ the with statement is inside the block of the declaration: the field hides the variable }
procedure WithInBlock;
var
  r: TRec;
begin
  var Count := 1;
  with r do
    Count := 2;
  Check(Count, 1, 3);
  Check(r.Count, 2, 4);
end;

{ the with statement has ended }
procedure AfterWith;
var
  r: TRec;
begin
  with r do
    Count := 3;
  var Count := 4;
  Check(Count, 4, 5);
  Check(r.Count, 3, 6);
end;

{ a private field of another unit's class hides nothing }
procedure InvisibleMember;
var
  o: THidden;
begin
  o := THidden.Create;
  with o do
  begin
    var Secret := 7;
    Size := Secret;
    Check(Secret, 7, 7);
  end;
  Check(o.Size, 7, 8);
  Check(o.GetSecret, 0, 9);
  o.Free;
end;

{ the names of an anonymous function hide the members of a with statement around it }
procedure InAnonymous;
var
  r: TRec;
  p: TProc;
begin
  r.Count := 1;
  with r do
    p := procedure
      begin
        var Count := 8;
        Count := Count + 1;
        Check(Count, 9, 10);
      end;
  p();
  Check(r.Count, 1, 11);
end;

begin
  OtherName;
  WithInBlock;
  AfterWith;
  InvisibleMember;
  InAnonymous;
end.
