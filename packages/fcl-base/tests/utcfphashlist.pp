{ Tests of TFPHashList lookups and collision chains }
unit utcFPHashList;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, punit, Contnrs;

// Registers the TFPHashList suite
procedure RegisterTests;

implementation

const
  // Keys without a shared bucket at capacity 389
  cKeys: array[0..5] of AnsiChar = ('A','B','C','D','E','G');


function TestNoCollisions: TTestString;

var
  lList: TFPHashList;
  lData: array[0..5] of Integer;
  i, lIndex: Integer;

begin
  Result:='';
  lList:=TFPHashList.Create;
  try
    lList.Capacity:=389;
    for i:=0 to 5 do
      begin
      lData[i]:=i;
      AssertEquals('Add index of '+cKeys[i],i,lList.Add(cKeys[i],@lData[i]));
      end;
    for i:=0 to 5 do
      begin
      lIndex:=lList.FindIndexOf(cKeys[i]);
      AssertEquals('Index of '+cKeys[i],i,lIndex);
      AssertEquals('Name of index '+IntToStr(i),String(cKeys[i]),String(lList.NameOfIndex(lIndex)));
      AssertEquals('Hash of index '+IntToStr(i),HashString(cKeys[i]),lList.HashOfIndex(lIndex));
      AssertEquals('No collision for '+cKeys[i],-1,lList.GetNextCollision(lIndex));
      AssertTrue('Data of '+cKeys[i],lList.Find(cKeys[i])=Pointer(@lData[i]));
      end;
  finally
    lList.Free;
  end;
end;


procedure RegisterTests;

var
  lSuite: PSuite;

begin
  lSuite:=AddSuite('TFPHashListTests');
  AddTest('NoCollisions', @TestNoCollisions, lSuite);
end;


end.
