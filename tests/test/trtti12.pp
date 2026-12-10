program trtti12;

{$MODE DELPHI}

uses
  TypInfo;

type
  PFoo = ^TFoo;
  TFoo = packed record
  public
    B: Byte;
    W: Word;
    L: LongWord;
    S: string;
    I: IInterface;
    A: TArray<byte>;
  end;

  { These names of 1 to 8 characters put the end of the type information's
    header (its kind and name) at every offset modulo 8 }
  A = record S: string; I: LongInt; end;
  AB = record S: string; I: LongInt; end;
  ABC = record S: string; I: LongInt; end;
  ABCD = record S: string; I: LongInt; end;
  ABCDE = record S: string; I: LongInt; end;
  ABCDEF = record S: string; I: LongInt; end;
  ABCDEFG = record S: string; I: LongInt; end;
  ABCDEFGH = record S: string; I: LongInt; end;

  TOpRec7 = record
    S: string;
    I: LongInt;
    class operator Initialize(var aRec: TOpRec7);
  end;

class operator TOpRec7.Initialize(var aRec: TOpRec7);
begin
  aRec.I := 7;
end;

var
  td: PTypeData;
  id: PRecInitData;
  Failures: LongInt = 0;

procedure Check(Info: PTypeInfo; Size: LongInt; HasOp: Boolean);
var
  Data: PTypeData;
  Init: PRecInitData;
begin
  Data := GetTypeData(Info);
  if (Data^.RecSize <> Size) or (Data^.TotalFieldCount <> 2) then
    begin
      writeln('FAIL ', Info^.Name, ': record size ', Data^.RecSize, ' (want ', Size,
        '), fields ', Data^.TotalFieldCount, ' (want 2)');
      Inc(Failures);
      Exit;
    end;
  Init := Data^.RecInitData;
  if (Init^.Terminator <> nil) or (Init^.Size <> Size) or (Init^.ManagedFieldCount <> 1) or
     (Assigned(Init^.ManagementOp) <> HasOp) then
    begin
      writeln('FAIL ', Info^.Name, ': init data terminator ', PtrUInt(Init^.Terminator),
        ' (want 0), size ', Init^.Size, ' (want ', Size, '), managed fields ',
        Init^.ManagedFieldCount, ' (want 1), management operators ', Assigned(Init^.ManagementOp),
        ' (want ', HasOp, ')');
      Inc(Failures);
    end;
end;

begin
  td := GetTypeData(TypeInfo(TFoo));

  id := td.RecInitData;
  if id.Terminator <> nil then
    Halt(1);

  if td.TotalFieldCount <> 6 then
    Halt(2);

  if id.ManagedFieldCount <> 3 then
    Halt(3);

  Check(TypeInfo(A), SizeOf(A), False);
  Check(TypeInfo(AB), SizeOf(AB), False);
  Check(TypeInfo(ABC), SizeOf(ABC), False);
  Check(TypeInfo(ABCD), SizeOf(ABCD), False);
  Check(TypeInfo(ABCDE), SizeOf(ABCDE), False);
  Check(TypeInfo(ABCDEF), SizeOf(ABCDEF), False);
  Check(TypeInfo(ABCDEFG), SizeOf(ABCDEFG), False);
  Check(TypeInfo(ABCDEFGH), SizeOf(ABCDEFGH), False);
  Check(TypeInfo(TOpRec7), SizeOf(TOpRec7), True);
  if Failures <> 0 then
    Halt(4);
end.
