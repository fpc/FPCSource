unit TestBasics;

{$IFDEF FPC}
  {$mode objfpc}{$H+}
{$ENDIF}

interface

uses
  fpcunit, testregistry,
  Classes, SysUtils, Variants, FmtBCD, db;

type

  { TTestBasics }

  TTestBasics = class(TTestCase)
  private
    function CreateDatasetWith3Fields: TDataset;
  protected
  published
    procedure TestParseSQL;
    // BuffersEqual compares the contents of the buffers
    procedure TestBuffersEqual;
    procedure TestInitFielddefsFromFields;
    procedure TestDoubleFieldDef;
    procedure TestFieldDefWithoutDS;
    procedure TestGetParamList;
    procedure TestGetFieldList;
    procedure TestExtractFieldName; //move record then copy. Is copy identical? Has record position changed?
    procedure TestCheckFieldNames;
    procedure TestFindField;
    // TLookupList.ValueOfKey for present and missing keys
    procedure TestLookupListValueOfKey;
    // Size of object fields is not checked as that of a scalar field
    procedure TestObjectFieldSize;
    // Size of a TADTField counts its child fields, with those of child ADT fields
    procedure TestADTFieldSize;
    // Setting BlockReadSize through a TDataSet reference reaches an override of SetBlockReadSize
    procedure TestBlockReadSizeOverride;
    // MoveBy through a TDataSet reference reaches an override
    procedure TestMoveByOverride;
    // TFieldDef.FieldClass and CreateField use GetFieldClass(FieldDef), which defaults to GetFieldClass(FieldType)
    procedure TestGetFieldClassPerFieldDef;
    // Default Size of TGuidField, TStringField and TWideStringField
    procedure TestDefaultStringFieldSizes;
    // FindParam and ParamByName return the first parameter of a name
    procedure TestFindParamFirstOfName;
    // AsFMTBCD and AsBCD bind a parameter
    procedure TestParamBCDBinds;
    // FindIndexForFields returns the index GetIndexForFields finds, or raises an exception
    procedure TestFindIndexForFields;
  end;

implementation

uses toolsunit;

Type
  HackedDataset = class(TDataset);

  { TMyDataset }

  TMyDataset = Class(TDataset)

  protected
    function GetRecord(Buffer: TRecordBuffer; GetMode: TGetMode; DoCheck: Boolean): TGetResult; override;
    procedure InternalClose; override;
    procedure InternalInitFieldDefs; override;
    procedure InternalOpen; override;
    function IsCursorOpen: Boolean; override;
  end;

  { Dataset whose cursor methods do nothing }
  TBareDataSet = class(TDataSet)
  protected
    function GetRecord(Buffer: TRecordBuffer; GetMode: TGetMode; DoCheck: Boolean): TGetResult; override;
    procedure InternalClose; override;
    procedure InternalHandleException; override;
    procedure InternalInitFieldDefs; override;
    procedure InternalOpen; override;
    function IsCursorOpen: Boolean; override;
  end;

  { Dataset that records the calls of SetBlockReadSize }
  TBlockReadDataSet = class(TBareDataSet)
  protected
    procedure SetBlockReadSize(aValue: Integer); override;
  public
    Calls: Integer;
    Seen: Integer;
  end;

  { Dataset that records the distance MoveBy is called with }
  TMoveByDataSet = class(TBareDataSet)
  public
    Distance: Longint;
    function MoveBy(aDistance: Longint): Longint; override;
  end;

  { Dataset that chooses the field class of the field definition W64 }
  TPerDefDataSet = class(TBareDataSet)
  protected
    function GetFieldClass(FieldDef: TFieldDef): TFieldClass; override;
  end;

  { Dataset that chooses the field class of ftString }
  TPerTypeDataSet = class(TBareDataSet)
  protected
    function GetFieldClass(FieldType: TFieldType): TFieldClass; override;
  end;

  TMyLargeintField = class(TLargeintField);
  TMyStringField = class(TStringField);

{ TBareDataSet }

function TBareDataSet.GetRecord(Buffer: TRecordBuffer; GetMode: TGetMode; DoCheck: Boolean): TGetResult;
begin
  Result:=grEOF;
end;

procedure TBareDataSet.InternalClose;
begin
end;

procedure TBareDataSet.InternalHandleException;
begin
end;

procedure TBareDataSet.InternalInitFieldDefs;
begin
end;

procedure TBareDataSet.InternalOpen;
begin
end;

function TBareDataSet.IsCursorOpen: Boolean;
begin
  Result:=False;
end;

{ TBlockReadDataSet }

procedure TBlockReadDataSet.SetBlockReadSize(aValue: Integer);
begin
  Inc(Calls);
  Seen:=aValue;
  inherited SetBlockReadSize(aValue);
end;

{ TPerDefDataSet }

function TPerDefDataSet.GetFieldClass(FieldDef: TFieldDef): TFieldClass;
begin
  if FieldDef.Name='W64' then
    Result:=TMyLargeintField
  else
    Result:=inherited GetFieldClass(FieldDef);
end;

{ TPerTypeDataSet }

function TPerTypeDataSet.GetFieldClass(FieldType: TFieldType): TFieldClass;
begin
  if FieldType=ftString then
    Result:=TMyStringField
  else
    Result:=inherited GetFieldClass(FieldType);
end;

{ TMyDataset }

function TMyDataset.GetRecord(Buffer: TRecordBuffer; GetMode: TGetMode; DoCheck: Boolean): TGetResult;
begin
  Result:=grOK;
  Raise ENotImplemented.Create('GetRecord not implemented');
end;

procedure TMyDataset.InternalClose;
begin
  Raise ENotImplemented.Create('Internalclose not implemented');
end;

procedure TMyDataset.InternalInitFieldDefs;
begin
  Raise ENotImplemented.Create('InternalInitFieldDefs not implemented');
end;

procedure TMyDataset.InternalOpen;
begin
  Raise ENotImplemented.Create('InternalOpen not implemented');
end;

function TMyDataset.IsCursorOpen: Boolean;
begin
  Result:=False;
  Raise ENotImplemented.Create('IsCursorOpen not implemented');
end;

{ TTestBasics }

function TTestBasics.CreateDatasetWith3Fields: TDataset;
var
  F: TField;
begin
  Result := TMyDataset.Create(nil);
  F := TIntegerField.Create(Result);
  F.FieldName := 'Field1';
  F.DataSet := Result;

  F := TIntegerField.Create(Result);
  F.FieldName := 'Field2';
  F.DataSet := Result;

  F := TIntegerField.Create(Result);
  F.FieldName := 'Field3';
  F.DataSet := Result;
end;

procedure TTestBasics.TestParseSQL;
var Params  : TParams;
    ReplStr : string;
    pb      : TParamBinding;
    i       : integer;
    SQLStr  : string;
begin
  Params := TParams.Create;

  AssertEquals(     'select * from table where id = $1',
    params.ParseSQL('select * from table where id = :id',true,True,True,psPostgreSQL));

  AssertEquals(     'select * from table where id = $1',
    params.ParseSQL('select * from table where id = :id',false,True,True,psPostgreSQL));

  AssertEquals(     'update test set 1=$1 2=$2 3=$3 4=$4 5=$5 6=$6 7=$7 8=$8 9=$9 where (id = $2)',
    params.ParseSQL('update test set 1=:1 2=:2 3=:par3 4=:par4 5=:par5 6=:par6 7=:par7 8=:par8 9=:par9 where (id = :2)',true,True,True,psPostgreSQL));

  AssertEquals(     'update test set 1=$1 2=$2 3=$3 4=$4 5=$5 6=$6 7=$7 8=$8 9=$9 where (id = $3) and (test=''$test'')',
    params.ParseSQL('update test set 1=:1 2=:2 3=:par3 4=:par4 5=:par5 6=:par6 7=:par7 8=:par8 9=:par9 where (id = :par3) and (test=''$test'')',true,true,true,psPostgreSQL));

  AssertEquals(     'update test set 1=$1 2=$2 3=$3 4=$4 5=$5 6=$6 7=$7 8=$8 9=$9 10=$10 11=$11 12=$5 where (id = $3) and (test=''$test'')',
    params.ParseSQL('update test set 1=:1 2=:2 3=:par3 4=:par4 5=:par5 6=:par6 7=:par7 8=:par8 9=:par9 10=:par10 11=:11 12=:par5 where (id = :par3) and (test=''$test'')',true,true,true,psPostgreSQL));

  AssertEquals(     'select * from table where id = $1',
    params.ParseSQL('select * from table where id = :id',true,true,false,psSimulated,pb,ReplStr));
  AssertEquals('$',ReplStr);

  AssertEquals(     'update test set 1=$1 2=$2 3=$3 4=$4 5=$5 6=$6 7=$7 8=$8 9=$9 where (id = $2)',
    params.ParseSQL('update test set 1=:1 2=:2 3=:par3 4=:par4 5=:par5 6=:par6 7=:par7 8=:par8 9=:par9 where (id = :2)',true,true,false,psSimulated,pb,ReplStr));
  AssertEquals('$',ReplStr);

  AssertEquals(     'update test set 1=$$1 2=$$2 3=$$3 4=$$4 5=$$5 6=$$6 7=$$7 8=$$8 9=$$9 where (id = $$3) and (test=''$test'')',
    params.ParseSQL('update test set 1=:1 2=:2 3=:par3 4=:par4 5=:par5 6=:par6 7=:par7 8=:par8 9=:par9 where (id = :par3) and (test=''$test'')',true,true,false,psSimulated,pb,ReplStr));
  AssertEquals('$$',ReplStr);

  AssertEquals(     'update test set 1=$$1 2=$$2 3=$$3 4=$$4 5=$$5 6=$$6 7=$$7 8=$$8 9=$$9 10=$$10 11=$$11 12=$$5 where (id = $$3) and (test=''$test'')',
    params.ParseSQL('update test set 1=:1 2=:2 3=:par3 4=:par4 5=:par5 6=:par6 7=:par7 8=:par8 9=:par9 10=:par10 11=:11 12=:par5 where (id = :par3) and (test=''$test'')',true,True,True,psSimulated));
  AssertEquals('$$',ReplStr);

  AssertEquals(     'update test set 1=$$$1 2=$$$2 3=$$$3 4=$$$4 5=$$$5 6=$$$6 7=$$$7 8=$$$8 9=$$$9 10=$$$10 11=$$$11 12=$$$5 where (id$$ = $$$3) and (test$=''$test'')',
    params.ParseSQL('update test set 1=:1 2=:2 3=:par3 4=:par4 5=:par5 6=:par6 7=:par7 8=:par8 9=:par9 10=:par10 11=:11 12=:par5 where (id$$ = :par3) and (test$=''$test'')',true,true,False,psSimulated,pb,ReplStr));
  AssertEquals('$$$',ReplStr);

  AssertEquals(     'select * from table where id = ?',
    params.ParseSQL('select * from table where id = :id',true,true,true,psInterbase));

// Test bug 10345
  AssertEquals(     'select email from table where upper(email) like ''%''||?||''%''',
    params.ParseSQL('select email from table where upper(email) like ''%''||:email||''%''',true,true,true,psInterbase));

// Test escape-sequences:
  AssertEquals(     'select * from table where ''id '''' = :id''',
    params.ParseSQL('select * from table where ''id '''' = :id''',true,False,True,psPostgreSQL));

  AssertEquals(     'select * from table where "id "" = :id"',
    params.ParseSQL('select * from table where "id "" = :id"',true,False,True,psPostgreSQL));

  AssertEquals(     'select * from table where "id \" = :id"',
    params.ParseSQL('select * from table where "id \" = :id"',true,True,False,psPostgreSQL));

  AssertEquals(     'select * from table where "id \" = $1',
    params.ParseSQL('select * from table where "id \" = :id',true,False,False,psPostgreSQL));

  AssertEquals(     'select * from table where "id  = :id\',
    params.ParseSQL('select * from table where "id  = :id\',true,True,True,psInterbase));

// Test strange-field names
  AssertEquals(     'select * from table where "field-name" = ?',
    params.ParseSQL('select * from table where "field-name" = :"field-name"',true,True,True,psInterbase));
  AssertEquals('field-name',Params.Items[0].Name);

  AssertEquals(     'select * from table where "field-name" = ?',
    params.ParseSQL('select * from table where "field-name" = :"field-name',true,True,True,psInterbase));

// Test more than 99 params - bug 19645
  SQLStr := 'update test set';
  for i := 1 to 101 do
    SQLStr := format('%s field%d=:par%d', [SQLStr,i,i]);
  AssertEquals( StringReplace(SQLStr, ':par', '$', [rfReplaceAll]),
    Params.ParseSQL(SQLStr, True, True, True, psPostgreSQL) );

// Test comments:
  // Simple comment
  AssertEquals(     'select * from table where id= --comment :c'#10'$1-$2 or id= --:c'#13'-$3',
    Params.ParseSQL('select * from table where id= --comment :c'#10':a-:b or id= --:c'#13'-:d', True, True, True, psPostgreSQL));
  // Bracketed comment
  AssertEquals(     'select * from table where id=/*comment :c*/$1-$2',
    Params.ParseSQL('select * from table where id=/*comment :c*/:a-:b', True, True, True, psPostgreSQL));
  AssertEquals(     'select * from table where id=/*comment :c**/$1-$2',
    Params.ParseSQL('select * from table where id=/*comment :c**/:a-:b', True, True, True, psPostgreSQL));
  // Consecutive comments, with quote in second comment
  AssertEquals(     '--c1'#10'--c'''#10'select '':a'' from table where id=$1',
    Params.ParseSQL('--c1'#10'--c'''#10'select '':a'' from table where id=:id', True, True, True, psPostgreSQL));

  Params.Free;
end;

procedure TTestBasics.TestBuffersEqual;
var
  lBuf1, lBuf2: array[0..15] of Byte;
begin
  FillChar(lBuf1,SizeOf(lBuf1),1);
  lBuf2:=lBuf1;
  AssertTrue('Same contents',BuffersEqual(@lBuf1,@lBuf2,SizeOf(lBuf1)));
  lBuf2[15]:=2;
  AssertFalse('Different last byte',BuffersEqual(@lBuf1,@lBuf2,SizeOf(lBuf1)));
end;

procedure TTestBasics.TestInitFielddefsFromFields;

var ds       : TDataset;
    F1,F2,F3 : Tfield;

  Procedure CompareFieldAndFieldDef(Fld: TField; FldDef : TFieldDef);

  begin
    AssertEquals(Fld.FieldName,FldDef.Name);
    AssertEquals(Fld.Size,FldDef.Size);
    AssertEquals(Fld.Required,FldDef.Required);
    AssertTrue(Fld.DataType=FldDef.DataType);
  end;

begin
  ds := TMyDataset.Create(nil);
  try

  F1:=TStringField.Create(ds);
  F1.Size := 10;
  F1.Name := 'StringFld';
  F1.FieldName := 'FStringFld';
  F1.Required := false;
  F1.Dataset:=ds;

  F2:=TIntegerField.Create(ds);
  F2.Name := 'IntegerFld';
  F2.FieldName := 'FIntegerFld';
  F2.Required := True;
  F2.Dataset:=ds;

  F3:=TBCDField.Create(ds);
  F3.Name := 'BCDFld';
  F3.FieldName := 'FBCDFld';
  F3.Required := false;
  F3.Dataset:=ds;
  (f3 as TBCDField).Precision := 2;

  HackedDataset(ds).InitFieldDefsFromfields;

  AssertEquals(3,ds.FieldDefs.Count);

  CompareFieldAndFieldDef(F1,ds.FieldDefs[0]);
  CompareFieldAndFieldDef(F2,ds.FieldDefs[1]);
  CompareFieldAndFieldDef(F3,ds.FieldDefs[2]);
  finally
    ds.Free;
  end;

end;

procedure TTestBasics.TestDoubleFieldDef;
var ds : TDataset;
    PassException : boolean;
begin
  // If a second field with the same name is added to a TFieldDefs, an exception
  // should occur
  ds := TMyDataset.Create(nil);
  try
    ds.FieldDefs.Add('Field1',ftInteger);
    PassException:=False;
    try
      ds.FieldDefs.Add('Field1',ftString,10,false)
    except
      on E: EDatabaseError do PassException := True;
    end;
    AssertTrue(PassException);
  finally
    ds.Free;
  end;
end;

procedure TTestBasics.TestFieldDefWithoutDS;
var FieldDefs : TFieldDefs;
begin
  FieldDefs := TFieldDefs.Create(nil);
  try
    FieldDefs.Add('test',ftString);
  finally
    FieldDefs.Free;
  end;
end;

procedure TTestBasics.TestGetFieldList;
var
  ds: TDataSet;
  List: TList;
  ExceptionRaised: Boolean;
begin
  ds := CreateDatasetWith3Fields;
  try
    List := TList.Create;
    try
      //should not
      List.Clear;
      ds.GetFieldList(List, '');
      AssertEquals(0, List.Count);

      List.Clear;
      ExceptionRaised := False;
      try
        ds.GetFieldList(List, ' ');
      except
        on E: EDatabaseError do ExceptionRaised := True;
      end;
      AssertTrue(ExceptionRaised);

      List.Clear;
      ds.GetFieldList(List, 'Field1');
      AssertEquals(1, List.Count);

      List.Clear;
      ds.GetFieldList(List, ' Field1 ');
      AssertEquals(1, List.Count);

      List.Clear;
      ds.GetFieldList(List, 'Field1;Field2');
      AssertEquals(2, List.Count);

      List.Clear;
      ds.GetFieldList(List, 'Field1;Field2;');
      AssertEquals(2, List.Count);

      List.Clear;
      ds.GetFieldList(List, 'Field1;Field2;Field3');
      AssertEquals(3, List.Count);
    finally
      List.Destroy;
    end;
  finally
    ds.Destroy;
  end;
end;

procedure TTestBasics.TestGetParamList;
var
  Params: TParams;
  P: TParam;
  List: TList;
  ExceptionRaised: Boolean;
begin
  Params := TParams.Create(nil);
  try
    P := TParam.Create(Params, ptInput);
    P.Name := 'Param1';

    P := TParam.Create(Params, ptInput);
    P.Name := 'Param2';

    P := TParam.Create(Params, ptInput);
    P.Name := 'Param3';

    List := TList.Create;
    try
      List.Clear;
      Params.GetParamList(List, '');
      AssertEquals(0, List.Count);

      List.Clear;
      ExceptionRaised := False;
      try
        Params.GetParamList(List, ' ');
      except
        on E: EDatabaseError do ExceptionRaised := True;
      end;
      AssertTrue(ExceptionRaised);

      List.Clear;
      Params.GetParamList(List, 'Param1');
      AssertEquals(1, List.Count);

      List.Clear;
      Params.GetParamList(List, ' Param1 ');
      AssertEquals(1, List.Count);

      List.Clear;
      Params.GetParamList(List, 'Param1;');
      AssertEquals(1, List.Count);

      List.Clear;
      Params.GetParamList(List, 'Param1;Param2');
      AssertEquals(2, List.Count);

      List.Clear;
      Params.GetParamList(List, 'Param1;Param2;Param3');
      AssertEquals(3, List.Count);
    finally
      List.Destroy;
    end;
  finally
    Params.Destroy;
  end;
end;


procedure TTestBasics.TestExtractFieldName;
var
  i: Integer;
  Fields: String;
  FieldName: String;
begin
  Fields := '';
  i := 1;
  FieldName := ExtractFieldName(Fields, i);
  AssertEquals(1, i);
  AssertEquals('', FieldName);

  Fields := 'test';
  i := 1;
  FieldName := ExtractFieldName(Fields, i);
  AssertEquals(5, i);
  AssertEquals('test', FieldName);

  Fields := 'test;';
  i := 1;
  FieldName := ExtractFieldName(Fields, i);
  AssertEquals(6, i);
  AssertEquals('test', FieldName);

  Fields := ' test ';
  i := 1;
  FieldName := ExtractFieldName(Fields, i);
  AssertEquals(7, i);
  AssertEquals('test', FieldName);

  Fields := 'test;xxx';
  i := 1;
  FieldName := ExtractFieldName(Fields, i);
  AssertEquals(6, i);
  AssertEquals('test', FieldName);
  FieldName := ExtractFieldName(Fields, i);
  AssertEquals(9, i);
  AssertEquals('xxx', FieldName);
end;

procedure TTestBasics.TestCheckFieldNames;
var
  ds: TDataSet;
  ExceptionRaised: Boolean;
begin
  ds := CreateDatasetWith3Fields;
  try
    ExceptionRaised := False;
    try
      ds.Fields.CheckFieldNames('');
    except
      ExceptionRaised := True;
    end;
    AssertFalse(ExceptionRaised);

    ExceptionRaised := False;
    try
      ds.Fields.CheckFieldNames('Field1;Field2');
    except
      ExceptionRaised := True;
    end;
    AssertFalse(ExceptionRaised);

    ExceptionRaised := False;
    try
      ds.Fields.CheckFieldNames('Field1;NonExistentField');
    except
      ExceptionRaised := True;
    end;
    AssertTrue(ExceptionRaised);
  finally
    ds.Destroy;
  end;
end;

procedure TTestBasics.TestFindField;
var
  ds: TDataSet;
  F: TField;
begin
  ds := CreateDatasetWith3Fields;
  try
    F := ds.FindField('');
    AssertTrue(F = nil);

    F := ds.FindField('field3');
    AssertTrue(F <> nil);

    F := ds.FindField('NonExistentField');
    AssertTrue(F = nil);
  finally
    ds.Destroy;
  end;
end;

procedure TTestBasics.TestLookupListValueOfKey;
var
  lList: TLookupList;
begin
  lList:=TLookupList.Create;
  try
    lList.Add(1,'X');
    lList.Add(2,'Y');
    AssertEquals('Value of key 1','X',VarToStr(lList.ValueOfKey(1)));
    AssertEquals('Value of key 2','Y',VarToStr(lList.ValueOfKey(2)));
    AssertEquals('Value of a missing key','',VarToStr(lList.ValueOfKey(3)));
  finally
    lList.Free;
  end;
end;

procedure TTestBasics.TestObjectFieldSize;
var
  lObject: TObjectField;
  lBoolean: TBooleanField;
  lArray: TArrayField;
  lRefused: Boolean;
begin
  lObject:=TObjectField.Create(nil);
  try
    lObject.Size:=5;
    AssertEquals('Size of a TObjectField',5,lObject.Size);
  finally
    lObject.Free;
  end;
  lBoolean:=TBooleanField.Create(nil);
  try
    lRefused:=False;
    try
      lBoolean.Size:=4;
    except
      on E: EDatabaseError do
        lRefused:=True;
    end;
    AssertTrue('A TBooleanField refuses a size',lRefused);
  finally
    lBoolean.Free;
  end;
  lArray:=TArrayField.Create(nil);
  try
    AssertEquals('Size of a new TArrayField',10,lArray.Size);
    lArray.Size:=3;
    AssertEquals('Size of a TArrayField after setting it',3,lArray.Size);
  finally
    lArray.Free;
  end;
end;

procedure TTestBasics.TestADTFieldSize;

  function AddChild(aClass: TFieldClass; aParent: TObjectField; const aName: string): TField;
  begin
    Result:=aClass.Create(nil);
    Result.FieldName:=aName;
    Result.ParentField:=aParent;
  end;

var
  lADT, lInner: TADTField;
  lArray: TArrayField;
  lLast: TField;
begin
  lADT:=TADTField.Create(nil);
  try
    AssertEquals('No child fields',0,lADT.Size);
    AddChild(TStringField,lADT,'Street');
    AddChild(TStringField,lADT,'City');
    AssertEquals('Two child fields',2,lADT.Size);
    lADT.Size:=7;
    AssertEquals('Setting Size does not change it',2,lADT.Size);
    lInner:=TADTField(AddChild(TADTField,lADT,'Inner'));
    AddChild(TStringField,lInner,'A');
    AddChild(TStringField,lInner,'B');
    AssertEquals('A nested ADT field',2,lInner.Size);
    AssertEquals('A child ADT field counts with its own child fields',5,lADT.Size);
    AddChild(TStringField,lInner,'C');
    AssertEquals('A child field added to the child ADT field, read through a TField',6,TField(lADT).Size);
    lArray:=TArrayField(AddChild(TArrayField,lADT,'Arr'));
    AddChild(TIntegerField,lArray,'E1');
    AddChild(TIntegerField,lArray,'E2');
    AssertEquals('A child array field counts once',7,lADT.Size);
    lLast:=AddChild(TStringField,lADT,'Last');
    AssertEquals('Another child field',8,lADT.Size);
    lLast.ParentField:=nil;
    lLast.Free;
    AssertEquals('A child field taken out again',7,lADT.Size);
  finally
    lADT.Free;
  end;
end;

procedure TTestBasics.TestBlockReadSizeOverride;
var
  lBare: TBlockReadDataSet;
  lDataSet: TDataSet;
  lRaised: Boolean;
begin
  lBare:=TBlockReadDataSet.Create(nil);
  try
    lBare.Seen:=-1;
    lDataSet:=lBare;
    lDataSet.BlockReadSize:=0;
    AssertEquals('Calls of the override after BlockReadSize:=0',1,lBare.Calls);
    AssertEquals('Value seen by the override',0,lBare.Seen);
    AssertEquals('BlockReadSize',0,lDataSet.BlockReadSize);
    lRaised:=False;
    try
      lDataSet.BlockReadSize:=3;
    except
      on E: EDatabaseError do
        lRaised:=True;
    end;
    AssertEquals('Calls of the override after BlockReadSize:=3',2,lBare.Calls);
    AssertEquals('Value seen by the override',3,lBare.Seen);
    AssertTrue('An inactive dataset refuses a positive BlockReadSize',lRaised);
  finally
    lBare.Free;
  end;
end;

function TMoveByDataSet.MoveBy(aDistance: Longint): Longint;
begin
  Distance:=aDistance;
  Result:=1;
end;

procedure TTestBasics.TestMoveByOverride;
var
  lMoveBy: TMoveByDataSet;
  lDataSet: TDataSet;
begin
  lMoveBy:=TMoveByDataSet.Create(nil);
  try
    lDataSet:=lMoveBy;
    AssertEquals('Result of the override',1,lDataSet.MoveBy(5));
    AssertEquals('Distance seen by the override',5,lMoveBy.Distance);
    lDataSet.Next;
    AssertEquals('Distance when Next is called',1,lMoveBy.Distance);
    lDataSet.Prior;
    AssertEquals('Distance when Prior is called',-1,lMoveBy.Distance);
  finally
    lMoveBy.Free;
  end;
end;

procedure TTestBasics.TestGetFieldClassPerFieldDef;
var
  lPerDef: TPerDefDataSet;
  lPerType: TPerTypeDataSet;
  lPlain: TBareDataSet;
begin
  lPerDef:=TPerDefDataSet.Create(nil);
  try
    lPerDef.FieldDefs.Add('W64',ftLargeint);
    lPerDef.FieldDefs.Add('I64',ftLargeint);
    AssertTrue('FieldClass of the definition chosen by the dataset',lPerDef.FieldDefs[0].FieldClass=TMyLargeintField);
    AssertTrue('FieldClass of another definition',lPerDef.FieldDefs[1].FieldClass=TLargeintField);
    AssertEquals('Class of the field created for the chosen definition',TMyLargeintField,lPerDef.FieldDefs[0].CreateField(lPerDef).ClassType);
    AssertEquals('Class of the field created for another definition',TLargeintField,lPerDef.FieldDefs[1].CreateField(lPerDef).ClassType);
  finally
    lPerDef.Free;
  end;
  lPerType:=TPerTypeDataSet.Create(nil);
  try
    lPerType.FieldDefs.Add('S',ftString,10);
    AssertTrue('FieldClass from GetFieldClass(FieldType)',lPerType.FieldDefs[0].FieldClass=TMyStringField);
    AssertEquals('Class of the field created from GetFieldClass(FieldType)',TMyStringField,lPerType.FieldDefs[0].CreateField(lPerType).ClassType);
  finally
    lPerType.Free;
  end;
  lPlain:=TBareDataSet.Create(nil);
  try
    lPlain.FieldDefs.Add('S',ftString,10);
    AssertTrue('FieldClass without an override',lPlain.FieldDefs[0].FieldClass=TStringField);
  finally
    lPlain.Free;
  end;
end;

procedure TTestBasics.TestDefaultStringFieldSizes;
var
  lField: TField;
begin
  lField:=TGuidField.Create(nil);
  try
    AssertEquals('TGuidField.Size',38,lField.Size);
  finally
    lField.Free;
  end;
  lField:=TStringField.Create(nil);
  try
    AssertEquals('TStringField.Size',20,lField.Size);
  finally
    lField.Free;
  end;
  lField:=TWideStringField.Create(nil);
  try
    AssertEquals('TWideStringField.Size',20,lField.Size);
  finally
    lField.Free;
  end;
end;

procedure TTestBasics.TestFindParamFirstOfName;
var
  lParams: TParams;
begin
  lParams:=TParams.Create;
  try
    lParams.CreateParam(ftInteger,'Id',ptInput).AsInteger:=1;
    lParams.CreateParam(ftInteger,'Name',ptInput).AsInteger:=2;
    lParams.CreateParam(ftInteger,'ID',ptInput).AsInteger:=3;
    AssertSame('FindParam returns the first parameter of a name',lParams[0],lParams.FindParam('id'));
    AssertEquals('ParamByName reads the first parameter of a name',1,lParams.ParamByName('Id').AsInteger);
    AssertSame('FindParam finds a name that occurs once',lParams[1],lParams.FindParam('name'));
    AssertNull('FindParam of a name not in the list',lParams.FindParam('missing'));
  finally
    lParams.Free;
  end;
end;

procedure TTestBasics.TestParamBCDBinds;
var
  lParams: TParams;
  lParam: TParam;
begin
  lParams:=TParams.Create(nil);
  try
    lParam:=lParams.CreateParam(ftUnknown,'p',ptInput);
    AssertFalse('A new parameter is not bound',lParam.Bound);
    lParam.AsFMTBCD:=StrToBCD('1.5',DefaultFormatSettings);
    AssertTrue('AsFMTBCD binds',lParam.Bound);
    AssertTrue('AsFMTBCD sets ftFMTBcd',lParam.DataType=ftFMTBcd);
    AssertEquals('AsFMTBCD reads back',BCDToStr(StrToBCD('1.5',DefaultFormatSettings),DefaultFormatSettings),BCDToStr(lParam.AsFMTBCD,DefaultFormatSettings));
    lParam.Bound:=False;
    lParam.AsBCD:=2.5;
    AssertTrue('AsBCD binds',lParam.Bound);
  finally
    lParams.Free;
  end;
end;

procedure TTestBasics.TestFindIndexForFields;
var
  lDefs: TIndexDefs;
begin
  lDefs:=TIndexDefs.Create(nil);
  try
    lDefs.Add('ByName','Name;City',[]);
    lDefs.Add('ById','Id',[ixUnique]);
    AssertSame('Index on one field',lDefs[1],lDefs.FindIndexForFields('id'));
    AssertSame('First field of an index',lDefs[0],lDefs.FindIndexForFields('Name'));
    try
      lDefs.FindIndexForFields('City');
      Fail('No exception for fields without an index');
    except
      on EDatabaseError do;
    end;
  finally
    lDefs.Free;
  end;
end;

initialization
  RegisterTest(TTestBasics);
end.
