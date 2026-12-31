unit utfgl;

{$mode objfpc}
{$h+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  utrtl, System.SysUtils, System.PUnit, System.FGL;
{$ELSE FPC_DOTTEDUNITS}
uses
  utrtl, SysUtils, punit, fgl;
{$ENDIF FPC_DOTTEDUNITS}

type
  TIntList = specialize TFPGList<Integer>;
  TAnsiStringList = specialize TFPGList<AnsiString>;
  TIntegerList = TIntList;
  TStringMap = specialize TFPGMap<string, string>;

  TInteger = class
    I: Integer;
    constructor Create(AI: Integer);
  end;

  TIntSimpleList = specialize TFPGList<Integer>;
  TIntObjectList = specialize TFPGObjectList<TInteger>;

implementation

Function TestListAssign : TTestString;
// Converted from  tgeneric23.pp

var
  A, B: TIntList;
  i: Integer;

begin
  Result:='';
  B:=nil;
  A:=TIntList.Create;
  try
    B:=TIntList.Create;
    for i:=0 to 9 do
      A.Add(i);
    B.Assign(A);
    for i:=0 to 9 do
      if not AssertEquals('Element '+IntToStr(I),I,B[i]) then
        Exit;
  finally
    A.Free;
    B.Free;
  end;
end;

Function TestListAddList : TTestString;

var
  A, B: TIntList;
  i: Integer;

begin
  Result:='';
  B:=nil;
  A:=TIntList.Create;
  try
    B:=TIntList.Create;
    for i:=0 to 9 do
      A.Add(i);
    B.Add(0);
    B.Add(1);
    B.Add(2);
    B.AddList(A);
    for i:=0 to 2 do
      if not AssertEquals('existing Element '+IntToStr(I),I,B[i]) then
        Exit;
    for i:=0 to 9 do
      if not AssertEquals('Element '+IntToStr(I),I,B[i+3]) then
        Exit;
  finally
    A.Free;
    B.Free;
  end;
end;


Function TestStringListAssign : TTestString;
// Converted from  tgeneric23.pp

var
  A, B: TAnsiStringList;
  i: Integer;

begin
  Result:='';
  B:=nil;
  A:=TAnsiStringList.Create;
  try
    B:=TAnsiStringList.Create;
    for i:=0 to 9 do
      A.Add(IntToStr(i));
    B.Assign(A);
    for i:=0 to 9 do
      if not AssertEquals('Element '+IntToStr(I),IntToStr(I),B[i]) then
        Exit;
  finally
    A.Free;
    B.Free;
  end;
end;


Function TestListAdd : TTestString;

// Converted from tb0657

const
  c = 3;

var
  l: TIntList;
  i: LongInt;
begin
  Result:='';
  l := TIntList.Create;
  try
    for i := 0 to c do
      l.Add(i);
    for i := 0 to l.Count - 1 do
      if l.List^[i] <> i then
        if not AssertEquals('Element '+IntToStr(I),I,l.List^[i]) then
          exit;
  finally
    l.Free;
  end;
end;

Function TestMapBasic : TTestString;
// converted from tw11354.pp

var
  m: TStringMap;
  c: Char;
  lValues: String;
begin
  Result:='';
  m := TStringMap.Create;
  try
    m.Add('a', 'hello');
    m.Add('b', ' ');
    m.Add('c', 'world!');
    AssertEquals('a','hello',m['a']);
    AssertEquals('b',' ',m['b']);
    AssertEquals('c','world!',m['c']);
    lValues:='';
    for c:='a' to 'c' do
      lValues:=lValues+m[c];
    AssertEquals('Index with a character','hello world!',lValues);
  finally
    M.Free;
  end;
end;

Function TestMapBasicFind : TTestString;
// converted from TW15500

var
  map: TStringMap;

const
  strings: array[0..4] of string =
    ('BaseDir', 'OutputDir', 'ModelName', 'Unit', 'SimSoftware');
var
  i, j: integer;
begin
  Result:='';
  map := TStringMap.Create;
  try
    map.Sorted := True;
    for i := low(strings) to high(strings) do
      map.add(strings[i], inttostr(i));
    for i := low(strings) to high(strings) do
      begin
      if not AssertTrue('Found : '+strings[i],map.Find(strings[i],J)) then exit;
      if not AssertEquals('Data['+strings[i]+']', inttostr(i), map.data[j]) then exit;
      end;
  finally
    map.Free;
  end;
end;

constructor TInteger.Create(AI: Integer);

begin
  inherited Create;
  I := AI;
end;

function TestObjectList : TTestString;
// Converted from tw19874.pp

var
  SL: TIntSimpleList;
  OL: TIntObjectList;
  Temp: TInteger;
begin
  Result:='';
  SL := TIntSimpleList.Create;
  try
    try
      SL.First := 1;
      Fail('Assigning First on empty list should fail');
      exit;
    except
      on E: EListError do ;
    end;
    try
      SL.Last := 1;
      Fail( 'Assigning Last on empty list should fail');
      exit;
    except
      on E: EListError do ;
    end;
    SL.Add(1);
    SL.Add(2);
    SL.Add(3);
    if not AssertTrue('first', SL.First = 1) then  exit;
    if not AssertTrue('last', SL.Last = 3) then exit;
    SL.First := 111;
    SL.Last := 333;
    if not AssertTrue('Assign first ',SL.First = 111) then exit;
    if not AssertTrue('Assign last',SL.Last = 333) then exit;
    if not AssertTrue('Index first is 0',SL[0] = 111) then exit;
    if not AssertTrue('Index last is 2',SL[2] = 333) then exit;
  finally SL.Free end;

  OL := TIntObjectList.Create(true);
  try
    try
      Temp := TInteger.Create(1);
      OL.First := Temp;
      Fail('Assigning First on empty list should fail');
      exit;
    except on E: EListError do Temp.Free; end;
    try
      Temp := TInteger.Create(1);
      OL.Last := TInteger.Create(1);
      Fail('Assigning last on empty list should fail');
      exit;
    except on E: EListError do Temp.Free; end;

    OL.Add(TInteger.Create(1));
    OL.Add(TInteger.Create(2));
    OL.Add(TInteger.Create(3));
    if not AssertTrue('First object',OL.First.I = 1) then exit;
    if not AssertTrue('Last object', OL.Last.I = 3) then exit;
    OL.First := TInteger.Create(111);
    OL.Last := TInteger.Create(333);
    if not AssertTrue('Assign first object',OL.First.I = 111) then exit;
    if not AssertTrue('Assign last object',OL.Last.I = 333) then exit;
    if not AssertTrue('Index first object is 0',OL[0].I = 111) then exit;
    if not AssertTrue('Index last objectis 2', OL[2].I = 333) then exit;
  finally OL.Free end;
end;

Function TestExtract : TTestString;

// converted from webtbs/tw19960.pp

var
  list: TIntegerList;
  i: Integer;

begin
  Result:='';
  list := TIntegerList.Create;
  try
    for i := 0 to 5 do
      list.Add(i);
    for i := 0 to 5 do
      if not AssertEquals('Extract result First at '+IntToStr(i),i,list.Extract(list.First)) then exit;
    AssertEquals('Count after extracting all',0,list.Count);
    for i := 0 to 5 do
      list.Add(i);
    for i := 2 to 4 do
      if not AssertEquals('Extract result at index '+IntToStr(I),I, list.Extract(i)) then exit;
  finally
    list.Free;
  end;
end;


Procedure RegisterFGLTests;

Var
  P : PSuite;

begin
  P:=EnsureSuite('FGL');
  AddTest('TestListAdd',@TestListAdd,P);
  AddTest('TestListAddList',@TestListAddList,P);
  AddTest('TestListAssign',@TestListAssign,P);
  AddTest('TestStringListAssign',@TestStringListAssign,P);
  AddTest('TestMapBasic',@TestMapBasic,P);
  AddTest('TestMapBasicFind',@TestMapBasicFind,P);
  AddTest('TestObjectList',@TestObjectlist,P);
  AddTest('TestExtract',@TestExtract,P);
end;

initialization
  RegisterFGLTests;
end.
