{ %SKIPTARGET=$nothread }
{ The thread that gives up the last reference to an object or a dynamic array, or
  finds that it has the only one, sees what another thread has written to it before
  that gave up its reference. A processor with a weak memory order showed old values. }

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

uses
{$ifdef unix}
  cthreads,
{$endif}
  Classes;

const
  ItemCount = 10000;
  RoundCount = 60;
  FieldCount = 12;

type
  { one checked value in 128 bytes }
  TField = record
    Value: LongInt;
    Fill: array[1..31] of LongInt;
  end;

  ICell = interface
    procedure Mark(Side: LongInt);
  end;

  TCell = class(TInterfacedObject, ICell)
  private
    FFields: array[0..FieldCount * 2] of TField;
  public
    destructor Destroy; override;
    procedure Mark(Side: LongInt);
  end;

  { checks its value when the array it is in goes away or gets shorter }
  TElement = record
    Field: TField;
    class operator Finalize(var E: TElement);
  end;
  TElements = array of TElement;

  TUser = class(TThread)
  private
    FSide: LongInt;
    procedure UseCell(Index: LongInt);
    procedure UseArray(Index: LongInt);
  protected
    procedure Execute; override;
  public
    constructor Create(Side: LongInt);
  end;

var
  Cells: array[0..1] of array of ICell;
  Arrays: array[0..1] of array of TElements;
  Round, Done, LostFields, LostElements: LongInt;

destructor TCell.Destroy;
var
  I: LongInt;
begin
  for I := 1 to FieldCount * 2 do
    if FFields[I].Value = 0 then
      InterlockedIncrement(LostFields);
  inherited Destroy;
end;

procedure TCell.Mark(Side: LongInt);
var
  I: LongInt;
begin
  for I := 1 to FieldCount do
    FFields[Side * FieldCount + I].Value := 1;
end;

class operator TElement.Finalize(var E: TElement);
begin
  if E.Field.Value = 0 then
    InterlockedIncrement(LostElements);
end;

constructor TUser.Create(Side: LongInt);
begin
  FSide := Side;
  inherited Create(False);
end;

procedure TUser.UseCell(Index: LongInt);
var
  Cell: ICell;
begin
  Cell := Cells[FSide][Index];
  Cells[FSide][Index] := nil;
  Cell.Mark(FSide);
  Cell := nil;
end;

procedure TUser.UseArray(Index: LongInt);
var
  A: TElements;
  I: LongInt;
begin
  A := Arrays[FSide][Index];
  Arrays[FSide][Index] := nil;
  for I := 1 to FieldCount do
    A[FSide * FieldCount + I].Field.Value := 1;
  case Index mod 3 of
    0: A := nil;
    1: SetLength(A, 1);
    2: Delete(A, 1, FieldCount * 2);
  end;
end;

procedure TUser.Execute;
var
  R, I: LongInt;
begin
  for R := 1 to RoundCount do
  begin
    while InterlockedCompareExchange(Round, 0, 0) < R do
      ThreadSwitch;
    ReadWriteBarrier;
    for I := 0 to ItemCount - 1 do
      if Odd(R) then
        UseCell(I)
      else
        UseArray(I);
    ReadWriteBarrier;
    InterlockedIncrement(Done);
  end;
end;

procedure MakeArray(Index: LongInt);
var
  A: TElements;
begin
  SetLength(A, FieldCount * 2 + 1);
  A[0].Field.Value := 1;
  Arrays[0][Index] := A;
  Arrays[1][Index] := A;
end;

var
  Users: array[0..1] of TUser;
  R, I: LongInt;
begin
  for I := 0 to 1 do
  begin
    SetLength(Cells[I], ItemCount);
    SetLength(Arrays[I], ItemCount);
  end;
  for I := 0 to 1 do
    Users[I] := TUser.Create(I);
  for R := 1 to RoundCount do
  begin
    for I := 0 to ItemCount - 1 do
      if Odd(R) then
      begin
        Cells[0][I] := TCell.Create;
        Cells[1][I] := Cells[0][I];
      end
      else
        MakeArray(I);
    InterlockedExchange(Done, 0);
    ReadWriteBarrier;
    InterlockedExchange(Round, R);
    while InterlockedCompareExchange(Done, 0, 0) < 2 do
      ThreadSwitch;
    ReadWriteBarrier;
  end;
  for I := 0 to 1 do
  begin
    Users[I].WaitFor;
    Users[I].Free;
  end;
  if (LostFields <> 0) or (LostElements <> 0) then
  begin
    WriteLn(LostFields, ' values of objects and ', LostElements, ' values of arrays were not seen');
    Halt(1);
  end;
end.
