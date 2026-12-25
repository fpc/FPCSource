{ %skipcpu=i8086,avr,z80 }

{ A stream can answer a Read with fewer bytes than asked before its end. TStream.CopyFrom with
  a Count of 0 and TStrings.LoadFromStream read such a source to its end all the same, and raise
  EReadError when a Read fails. }
program tstreamshortread;

{$mode objfpc}{$H+}

uses
  SysUtils, Classes;

type
  { answers at most Limit bytes for each Read, and -1 from the position FailAt on }
  TShortStream = class(TMemoryStream)
    Limit: LongInt;
    FailAt: Int64;
    function Read(var Buffer; Count: LongInt): LongInt; override;
  end;

function TShortStream.Read(var Buffer; Count: LongInt): LongInt;
begin
  if Position >= FailAt then
    exit(-1);
  if Count > Limit then
    Count := Limit;
  Result := inherited Read(Buffer, Count);
end;

var
  Errors: LongInt = 0;

procedure Error(const aText: string);
begin
  writeln(aText);
  Inc(Errors);
end;

{ lines of 9 characters }
function MakeSource(aSize, aLimit: LongInt; aFailAt: Int64 = MaxLongint): TShortStream;
var
  i: LongInt;
begin
  Result := TShortStream.Create;
  Result.SetSize(aSize);
  for i := 0 to aSize - 1 do
    if i mod 10 = 9 then
      PByte(Result.Memory)[i] := 10
    else
      PByte(Result.Memory)[i] := 65 + i mod 26;
  Result.Limit := aLimit;
  Result.FailAt := aFailAt;
end;

procedure CheckCopy(aSize, aLimit: LongInt);
var
  lSource: TShortStream;
  lDest: TMemoryStream;
  lCopied: Int64;
begin
  lSource := MakeSource(aSize, aLimit);
  lDest := TMemoryStream.Create;
  { the whole source is copied, from wherever it stands }
  lSource.Position := aSize div 2;
  lCopied := lDest.CopyFrom(lSource, 0);
  if (lCopied <> aSize) or (lDest.Size <> aSize) or
     ((aSize > 0) and (CompareByte(lSource.Memory^, lDest.Memory^, aSize) <> 0)) then
    Error(Format('CopyFrom, %d bytes, %d at a time: result %d, %d written', [aSize, aLimit, lCopied, lDest.Size]));
  lDest.Free;
  lSource.Free;
end;

procedure CheckLoad(aSize, aLimit: LongInt);
var
  lSource: TShortStream;
  lList: TStringList;
  lKind, lLength, i: LongInt;
  lName: string;
begin
  for lKind := 0 to 2 do
  begin
    lSource := MakeSource(aSize, aLimit);
    lList := TStringList.Create;
    lName := '';
    case lKind of
      0: begin
        lName := 'the default encoding';
        lList.LoadFromStream(lSource);
      end;
      1: begin
        lName := 'encoding ignored';
        lList.LoadFromStream(lSource, True);
      end;
      2: begin
        lName := 'UTF-8';
        lList.LoadFromStream(lSource, TEncoding.UTF8);
      end;
    end;
    lLength := 0;
    for i := 0 to lList.Count - 1 do
      Inc(lLength, Length(lList[i]));
    if (lList.Count <> (aSize + 9) div 10) or (lLength <> aSize - aSize div 10) or
       ((aSize >= 10) and (lList[aSize div 10 - 1][9] <> Chr(65 + (aSize div 10 * 10 - 2) mod 26))) then
      Error(Format('LoadFromStream, %s, %d bytes, %d at a time: %d lines, %d characters', [lName, aSize, aLimit, lList.Count, lLength]));
    lList.Free;
    lSource.Free;
  end;
end;

procedure CheckFail(aSize, aLimit: LongInt; aFailAt: Int64);
var
  lSource: TShortStream;
  lDest: TMemoryStream;
  lList: TStringList;
  lKind: LongInt;
  lResult: string;
begin
  for lKind := 0 to 2 do
  begin
    lSource := MakeSource(aSize, aLimit, aFailAt);
    lDest := TMemoryStream.Create;
    lList := TStringList.Create;
    lList.Add('kept');
    lResult := 'no exception';
    try
      case lKind of
        0: lDest.CopyFrom(lSource, 0);
        1: lList.LoadFromStream(lSource);
        2: lList.LoadFromStream(lSource, True);
      end;
    except
      on E: Exception do
        lResult := E.ClassName;
    end;
    if (lResult <> 'EReadError') or (lList.Count <> 1) then
      Error(Format('a Read that fails after %d bytes, %d: %s, %d lines', [aFailAt, lKind, lResult, lList.Count]));
    lList.Free;
    lDest.Free;
    lSource.Free;
  end;
end;

const
  { of CopyFrom }
  BlockSize = $20000;
  { the first buffer of LoadFromStream }
  LoadSize = 1024;

begin
  CheckCopy(0, 100);
  CheckCopy(1000, 1);
  CheckCopy(1000, 999);
  CheckCopy(1000, MaxLongint);
  CheckCopy(BlockSize, BlockSize);
  CheckCopy(BlockSize + 1000, 4096);
  CheckCopy(BlockSize + 1000, BlockSize);
  CheckCopy(3 * BlockSize, BlockSize);

  CheckLoad(0, 100);
  CheckLoad(1000, 1);
  CheckLoad(1000, 999);
  CheckLoad(1000, MaxLongint);
  CheckLoad(LoadSize, LoadSize);
  CheckLoad(LoadSize, LoadSize div 2);
  CheckLoad(LoadSize + 1, LoadSize);
  { ends with the second buffer }
  CheckLoad(3 * LoadSize, 1000);
  CheckLoad(100000, 1000);
  CheckLoad(100000, MaxLongint);

  CheckFail(1000, 300, 0);
  CheckFail(1000, 300, 600);
  if Errors <> 0 then
    Halt(1);
  writeln('ok');
end.
