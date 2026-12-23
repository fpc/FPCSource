{ Tests on TMemDataset, TBufDataset, TDbf, TSdfDataSet and TExtJSJSONObjectDataSet instances that the tests create themselves; registered for every connector }
unit TestLocalDatasets;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry,
  Classes, SysUtils, Variants, FmtBCD, db, dbconst, memds, bufdataset, dbf, sdfdata, sqldb;

type

  { TTestLocalDatasets }

  TTestLocalDatasets = class(TTestCase)
  private
    FSeen: UnicodeString;
    FRefuse: Boolean;
    FTryLocate: Boolean;
    FLocateRaised: Boolean;
    FSeenBefore: Integer;
    FSeenAfter: Integer;
    FLimit: Integer;
    FCancelEvents: Integer;
    FValidated: string;
    procedure DoValidate(Sender: TField);
    procedure DoFilterRecord(DataSet: TDataSet; var Accept: Boolean);
    procedure DoLimitFilter(DataSet: TDataSet; var Accept: Boolean);
    procedure DoRefuseRecord(DataSet: TDataSet);
    function FailedLocate(aDataSet: TDataSet): Boolean;
    function FailedLookup(aDataSet: TDataSet): Boolean;
    procedure DoCountCancel(DataSet: TDataSet);
    procedure DoValidateBuffer(Sender: TField);
    function NewBufDataset: TBufDataset;
    // An open TBufDataset with one field of each type, named F0, F1, ..., in a new record
    function NewTypedDataset(const aTypes: array of TFieldType; const aSizes: array of Integer): TBufDataset;
    // Whether reading AsGuid, or setting it, raises an EDatabaseError
    function GuidRefused(aField: TField; aSet: Boolean): Boolean;
    procedure CheckTextFile(aData: TFixedFormatDataSet; const aLine, aChangedLine: string);
    procedure CheckConvert(aDataSet: TDataSet; aField: TField; aToNative: Boolean; const aWhat: string);
    procedure CheckDataSize(aField: TField; const aValue, aStored: string);
    procedure CheckAfter(const aWhat: string; aRaised: Boolean; aDataSet: TDataSet; aState: TDataSetState);
    procedure CheckFilterRaises(const aWhat: string; aDataSet: TDataSet);
  published
    // Append and Edit on a TMemDataset add records
    procedure TestMemDatasetAppend;
    // Lookup on an empty TMemDataset returns Null
    procedure TestMemDatasetLookupEmpty;
    // An empty TDbf date field reads as 0 and becomes Null when set to ''
    procedure TestDbfEmptyDate;
    // AsAnsiString of a TWideStringField converts in both directions, also through SetFields
    procedure TestWideStringAsAnsiString;
    // A transliterated TStringField hands Translate at most DataSize-1 characters and separate buffers
    procedure TestStringFieldTransliterate;
    // A TWideStringField larger than dsMaxStringSize stores its whole value, also as seen by OnValidate
    procedure TestLargeWideStringValidate;
    // Values read, written and validated through a TValueBuffer
    procedure TestValueBuffer;
    // A dataset can override the methods that take a TValueBuffer
    procedure TestValueBufferOverride;
    // TUnsignedAutoIncField has the values of an auto-increment field up to 4294967295
    procedure TestUnsignedAutoIncField;
    // DataConvert of a TWideStringField writes at most DataSize bytes and a value is truncated to Size
    procedure TestWideStringDataConvert;
    // A ftFixedWideChar field stores and converts its text as a ftWideString field does
    procedure TestFixedWideCharDataConvert;
    // TFMTBCDField.AsCurrency stores the value whatever the scale of the field
    procedure TestFMTBCDAsCurrency;
    // A null TLongWordField has an empty AsString, as the other numeric fields
    procedure TestLongWordNullAsString;
    // TParam.AssignFromField and AssignToField take the text of a wide memo field
    procedure TestParamWideMemo;
    // A Null parameter assigned to a field clears the field
    procedure TestNullParamToField;
    // TField.Clear empties a field of a TSdfDataSet
    procedure TestSdfClearField;
    // The message of an EUpdateError is the native error text, '%' included
    procedure TestUpdateErrorMessage;
    // PSGetUpdateException of a dataset passes on the message of the exception
    procedure TestDatasetUpdateErrorMessage;
    // PSGetUpdateException of a TSQLQuery adds the message to its own text
    procedure TestQueryUpdateErrorMessage;
    // Failed Locate and Lookup leave the dataset usable and allocate nothing
    procedure TestFailedLocateLookup;
    // A failed Locate inside a filter event leaves the current record in place
    procedure TestLocateInFilterEvent;
    // A raising filter event leaves a TBufDataset usable
    procedure TestBufDatasetFilterRaises;
    // A raising filter event leaves a TDbf usable
    procedure TestDbfFilterRaises;
    // All fields of a TSdfDataSet and of a TFixedFormatDataSet are read and written
    procedure TestSdfFields;
    procedure TestFixedFormatFields;
    // The field definition made from a persistent ADT field keeps the size that is stored in the field
    procedure TestADTFieldDefSize;
    // A TMemDataset reads and writes DataSize bytes of a value
    procedure TestMemDatasetDataSize;
    // A JSON dataset reads and writes DataSize bytes of a value, also when the text in the JSON data is longer than the field
    procedure TestJSONDatasetDataSize;
    // A raising filter event leaves a TSdfDataSet usable
    procedure TestSdfFilterRaises;
    // LoadFromStream of a truncated stream leaves the dataset closed and usable
    procedure TestLoadTruncatedStream;
    // ApplyUpdates whose resync raises leaves the dataset in browse state
    procedure TestApplyUpdatesResyncRaises;
    // MoveBy onto a record that follows a list of record buffers that is not full moves onto it
    procedure TestMoveByOntoAddedRecord;
    // GetDetailDataSets lists the datasets that are linked as details, but no nested one
    procedure TestGetDetailDataSets;
    // Insert, InsertRecord and AppendRecord that raise leave the dataset in browse state
    procedure TestInsertRaises;
    // An abandoned insert into a unidirectional dataset with records does not make it empty
    procedure TestInsertRaisesUniDirectional;
    // AsGuid of the fields that can hold a GUID, and of others
    procedure TestFieldAsGuid;
    // TParam.AsGuid, and a GUID parameter with fields and buffers
    procedure TestParamAsGuid;
    // AsBCD of the field classes that do not store a BCD or a floating point value
    procedure TestFieldAsBCD;
    // AsLargeUInt shares the 64 bits of AsLargeInt, and is text without a sign in a string field
    procedure TestFieldAsLargeUInt;
  end;

implementation

uses
  fpjson, jsonparser, extjsdataset;

type
  // The numbers 1 to Count, read forward only; accepts Insert
  TNumberDataset = class(TDataSet)
  private
    FCount: Integer;
    FIsOpen: Boolean;
    FCursor: Integer;
  protected
    function AllocRecordBuffer: TRecordBuffer; override;
    procedure FreeRecordBuffer(var Buffer: TRecordBuffer); override;
    function GetCanModify: Boolean; override;
    function GetRecord(Buffer: TRecordBuffer; GetMode: TGetMode; DoCheck: Boolean): TGetResult; override;
    procedure InternalClose; override;
    procedure InternalFirst; override;
    procedure InternalInitFieldDefs; override;
    procedure InternalInitRecord(Buffer: TRecordBuffer); override;
    procedure InternalOpen; override;
    function IsCursorOpen: Boolean; override;
  public
    constructor Create(aOwner: TComponent); override;
    function GetFieldData(Field: TField; Buffer: Pointer): Boolean; override;
  end;

constructor TNumberDataset.Create(aOwner: TComponent);
begin
  inherited Create(aOwner);
  SetUniDirectional(True);
end;

function TNumberDataset.AllocRecordBuffer: TRecordBuffer;
begin
  Result:=AllocMem(SizeOf(LongInt));
end;

procedure TNumberDataset.FreeRecordBuffer(var Buffer: TRecordBuffer);
begin
  FreeMem(Buffer);
  Buffer:=nil;
end;

function TNumberDataset.GetCanModify: Boolean;
begin
  Result:=True;
end;

function TNumberDataset.GetRecord(Buffer: TRecordBuffer; GetMode: TGetMode; DoCheck: Boolean): TGetResult;
begin
  if (GetMode<>gmNext) or (FCursor=FCount) then
    Exit(grEOF);
  Inc(FCursor);
  PLongInt(Buffer)^:=FCursor;
  Result:=grOK;
end;

procedure TNumberDataset.InternalClose;
begin
  FIsOpen:=False;
  BindFields(False);
  if DefaultFields then
    DestroyFields;
end;

procedure TNumberDataset.InternalFirst;
begin
  FCursor:=0;
end;

procedure TNumberDataset.InternalInitFieldDefs;
begin
  FieldDefs.Clear;
  FieldDefs.Add('N',ftInteger);
end;

procedure TNumberDataset.InternalInitRecord(Buffer: TRecordBuffer);
begin
  PLongInt(Buffer)^:=0;
end;

procedure TNumberDataset.InternalOpen;
begin
  FCursor:=0;
  InternalInitFieldDefs;
  if DefaultFields then
    CreateFields;
  BindFields(True);
  FIsOpen:=True;
end;

function TNumberDataset.IsCursorOpen: Boolean;
begin
  Result:=FIsOpen;
end;

function TNumberDataset.GetFieldData(Field: TField; Buffer: Pointer): Boolean;
begin
  Result:=PLongInt(ActiveBuffer)^<>0;
  if Result and Assigned(Buffer) then
    PLongInt(Buffer)^:=PLongInt(ActiveBuffer)^;
end;

type
  EFilterRefused = class(Exception);
  EResyncRefused = class(Exception);

  { TMemDataset that records what Translate is given }
  TTranslateDataset = class(TMemDataset)
  public
    Longest: SizeInt;
    DestSize: SizeInt;
    SameBuffer: Boolean;
    function Translate(Src, Dest: PAnsiChar; ToOem: Boolean): Integer; override;
  end;

  { TMemDataset with access to PSGetUpdateException }
  TUpdateErrorDataset = class(TMemDataset);

  { TSQLQuery with access to PSGetUpdateException }
  TUpdateErrorQuery = class(TSQLQuery);

  { TBufDataset whose next Resync raises when Refuse is set }
  TResyncDataset = class(TBufDataset)
  public
    Refuse: Boolean;
    procedure Resync(Mode: TResyncMode); override;
  end;

  { TBufDataset that counts the calls of the methods that take a TValueBuffer }
  TValueBufferDataset = class(TBufDataset)
  public
    Reads, Writes: Integer;
    function GetFieldData(Field: TField; var Buffer: TValueBuffer; NativeFormat: Boolean): Boolean; override;
    procedure SetFieldData(Field: TField; Buffer: TValueBuffer; NativeFormat: Boolean); override;
  end;

  { TDataLink that tells the first record it shows and how far it last scrolled }
  TScrollLink = class(TDataLink)
  public
    Scrolled: Integer;
    function First: Integer;
  protected
    procedure DataSetScrolled(Distance: Integer); override;
  end;

const
  cExtra = 16;
  cFill = $5A;

{ TValueBufferDataset }

function TValueBufferDataset.GetFieldData(Field: TField; var Buffer: TValueBuffer; NativeFormat: Boolean): Boolean;
begin
  Inc(Reads);
  Result:=inherited GetFieldData(Field,Buffer,NativeFormat);
end;

procedure TValueBufferDataset.SetFieldData(Field: TField; Buffer: TValueBuffer; NativeFormat: Boolean);
begin
  Inc(Writes);
  inherited SetFieldData(Field,Buffer,NativeFormat);
end;

{ TTranslateDataset }

function TTranslateDataset.Translate(Src, Dest: PAnsiChar; ToOem: Boolean): Integer;
begin
  if ToOem and (Src=Dest) then
    SameBuffer:=True;
  Result:=StrLen(Src);
  if Result>Longest then
    Longest:=Result;
  if Result>DestSize-1 then
    Result:=DestSize-1;
  if Src<>Dest then
    Move(Src^,Dest^,Result);
  Dest[Result]:=#0;
end;

{ TResyncDataset }

procedure TResyncDataset.Resync(Mode: TResyncMode);
begin
  if Refuse then
    begin
    Refuse:=False;
    raise EResyncRefused.Create('refused by the resync');
    end;
  inherited Resync(Mode);
end;

{ TScrollLink }

function TScrollLink.First: Integer;
begin
  Result:=FirstRecord;
end;

procedure TScrollLink.DataSetScrolled(Distance: Integer);
begin
  inherited DataSetScrolled(Distance);
  Scrolled:=Distance;
end;

{ Adds an integer field N with the values 1 and 2 to aDataSet and opens it }
procedure FillDataset(aDataSet: TBufDataset);
begin
  aDataSet.FieldDefs.Add('N',ftInteger);
  aDataSet.CreateDataset;
  aDataSet.Append;
  aDataSet.FieldByName('N').AsInteger:=1;
  aDataSet.Post;
  aDataSet.Append;
  aDataSet.FieldByName('N').AsInteger:=2;
  aDataSet.Post;
  aDataSet.First;
end;

{ TTestLocalDatasets }

procedure TTestLocalDatasets.DoValidate(Sender: TField);
begin
  FSeen:=Sender.AsUnicodeString;
end;

procedure TTestLocalDatasets.DoFilterRecord(DataSet: TDataSet; var Accept: Boolean);
begin
  if FRefuse then
    raise EFilterRefused.Create('refused by the filter event');
  if FTryLocate then
    begin
    FTryLocate:=False;
    FSeenBefore:=DataSet.FieldByName('N').AsInteger;
    FLocateRaised:=FailedLocate(DataSet);
    FSeenAfter:=DataSet.FieldByName('N').AsInteger;
    end;
end;

procedure TTestLocalDatasets.DoLimitFilter(DataSet: TDataSet; var Accept: Boolean);
begin
  Accept:=DataSet.FieldByName('N').AsInteger<=FLimit;
end;

function TTestLocalDatasets.FailedLocate(aDataSet: TDataSet): Boolean;
begin
  Result:=False;
  try
    aDataSet.Locate('N','abc',[]);
  except
    on E: EDatabaseError do
      Result:=True;
  end;
end;

function TTestLocalDatasets.FailedLookup(aDataSet: TDataSet): Boolean;
begin
  Result:=False;
  try
    aDataSet.Lookup('N','abc','N');
  except
    on E: EDatabaseError do
      Result:=True;
  end;
end;

function TTestLocalDatasets.NewBufDataset: TBufDataset;
begin
  Result:=TBufDataset.Create(nil);
  FillDataset(Result);
end;

procedure TTestLocalDatasets.CheckConvert(aDataSet: TDataSet; aField: TField; aToNative: Boolean; const aWhat: string);
var
  lSrc: UnicodeString;
  lDest: array of Byte;
  i: Integer;
  lInside: Boolean;
begin
  lSrc:=StringOfChar(WideChar('y'),aField.Size+cExtra);
  lDest:=nil;
  SetLength(lDest,aField.DataSize+2*cExtra);
  FillChar(lDest[0],Length(lDest),cFill);
  aDataSet.DataConvert(aField,PWideChar(lSrc),@lDest[0],aToNative);
  lInside:=True;
  for i:=aField.DataSize to High(lDest) do
    if lDest[i]<>cFill then
      lInside:=False;
  AssertTrue(aWhat+': nothing written past DataSize',lInside);
  AssertEquals(aWhat+': converted text',Copy(lSrc,1,aField.Size),UnicodeString(PWideChar(@lDest[0])));
end;

{ aField has aStored as its value. Reads it into a buffer that goes on behind DataSize bytes, sets aValue, and writes the first value back
  from that buffer }
procedure TTestLocalDatasets.CheckDataSize(aField: TField; const aValue, aStored: string);
var
  lBuffer: array of Byte;
  i: Integer;
  lInside: Boolean;
begin
  lBuffer:=nil;
  SetLength(lBuffer,aField.DataSize+2*cExtra);
  FillChar(lBuffer[0],Length(lBuffer),cFill);
  AssertTrue(aField.FieldName+': not null',aField.GetData(@lBuffer[0]));
  lInside:=True;
  for i:=aField.DataSize to High(lBuffer) do
    if lBuffer[i]<>cFill then
      lInside:=False;
  AssertTrue(aField.FieldName+': nothing written past DataSize',lInside);
  AssertEquals(aField.FieldName+': value read by the field',aStored,aField.AsString);
  aField.DataSet.Edit;
  aField.AsString:=aValue;
  AssertEquals(aField.FieldName+': other value',aValue,aField.AsString);
  aField.SetData(@lBuffer[0]);
  aField.DataSet.Post;
  AssertEquals(aField.FieldName+': value written back',aStored,aField.AsString);
end;

procedure TTestLocalDatasets.CheckAfter(const aWhat: string; aRaised: Boolean; aDataSet: TDataSet; aState: TDataSetState);
begin
  AssertTrue(aWhat+': raised',aRaised);
  AssertEquals(aWhat+': state',Ord(aState),Ord(aDataSet.State));
  AssertFalse(aWhat+': controls enabled',aDataSet.ControlsDisabled);
end;

procedure TTestLocalDatasets.CheckFilterRaises(const aWhat: string; aDataSet: TDataSet);
var
  lRaised: Boolean;
begin
  aDataSet.OnFilterRecord:=@DoFilterRecord;
  FRefuse:=False;
  FTryLocate:=False;
  aDataSet.Filtered:=True;
  FRefuse:=True;
  lRaised:=False;
  try
    aDataSet.First;
    aDataSet.Next;
  except
    on E: EFilterRefused do
      lRaised:=True;
  end;
  FRefuse:=False;
  CheckAfter(aWhat+' with a filter event that raises',lRaised,aDataSet,dsBrowse);
  aDataSet.Filtered:=False;
  aDataSet.First;
  AssertFalse(aWhat+': records after the failed filter',aDataSet.EOF);
end;

procedure TTestLocalDatasets.TestMemDatasetAppend;
var
  lData: TMemDataset;
begin
  lData:=TMemDataset.Create(nil);
  try
    lData.FieldDefs.Add('NAME',ftString,20);
    lData.CreateTable;
    lData.Open;
    lData.Append;
    lData.Edit;
    lData.FieldByName('NAME').Value:='aaa';
    lData.Post;
    lData.Append;
    lData.Edit;
    lData.FieldByName('NAME').Value:='bbb';
    lData.Post;
    AssertEquals('RecordCount',2,lData.RecordCount);
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestMemDatasetLookupEmpty;
var
  lData: TMemDataset;
begin
  lData:=TMemDataset.Create(nil);
  try
    lData.FieldDefs.Add('NAME',ftString,20);
    lData.CreateTable;
    lData.Open;
    AssertTrue('Lookup on an empty dataset',VarIsNull(lData.Lookup('NAME','aaaa','NAME')));
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestDbfEmptyDate;
var
  lData: TDbf;
  lField: TField;
begin
  lData:=TDbf.Create(nil);
  try
    lData.Storage:=stoMemory;
    lData.TableName:='testdatestr';
    lData.FieldDefs.Add('DateField',ftDate);
    lData.CreateTable;
    lData.Open;
    lField:=lData.FieldByName('DateField');
    lData.Append;
    lData.Post;
    AssertEquals('AsFloat of an empty date',0.0,lField.AsFloat);
    lData.Edit;
    lField.AsDateTime:=Date;
    lData.Post;
    AssertEquals('AsDateTime after setting it',Date,lField.AsDateTime);
    lData.Edit;
    lField.AsString:='';
    lData.Post;
    AssertTrue('Null after AsString:=''''',lField.IsNull);
    AssertEquals('AsFloat after AsString:=''''',0.0,lField.AsFloat);
    lData.Close;
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestWideStringAsAnsiString;
var
  lData: TMemDataset;
  lField: TField;
  lValue: AnsiString;
begin
  lData:=TMemDataset.Create(nil);
  try
    lData.FieldDefs.Add('W',ftWideString,10);
    lData.CreateTable;
    lData.Open;
    lData.Append;
    lField:=lData.FieldByName('W');
    AssertEquals('Field class',TWideStringField,lField.ClassType);
    lField.AsAnsiString:='abc';
    AssertEquals('AsUnicodeString after AsAnsiString','abc',lField.AsUnicodeString);
    lField.AsUnicodeString:='xyz';
    AssertEquals('AsAnsiString after AsUnicodeString','xyz',lField.AsAnsiString);
    lValue:='uvw';
    lData.SetFields([lValue]);
    AssertEquals('AsUnicodeString after SetFields','uvw',lField.AsUnicodeString);
    lData.Post;
    AssertEquals('AsAnsiString after Post','uvw',lField.AsAnsiString);
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestStringFieldTransliterate;
var
  lData: TTranslateDataset;

  procedure Check(const aName: string);
  var
    lField: TStringField;
    lValue: AnsiString;
  begin
    lField:=lData.FieldByName(aName) as TStringField;
    lField.Transliterate:=True;
    lValue:=StringOfChar('a',lField.DataSize*2);
    lData.DestSize:=lField.DataSize;
    lData.Longest:=0;
    lData.SameBuffer:=False;
    lField.AsString:=lValue;
    AssertTrue(aName+': at most DataSize-1 characters given to Translate',lData.Longest<=lField.DataSize-1);
    AssertFalse(aName+': Translate gets separate buffers',lData.SameBuffer);
    AssertEquals(aName+': value',Copy(lValue,1,lField.DataSize-1),lField.AsString);
  end;

begin
  lData:=TTranslateDataset.Create(nil);
  try
    lData.FieldDefs.Add('S',ftString,5);
    lData.FieldDefs.Add('L',ftString,dsMaxStringSize+10);
    lData.CreateTable;
    lData.Open;
    lData.Append;
    Check('S');
    Check('L');
    lData.Post;
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestLargeWideStringValidate;
var
  lData: TMemDataset;
  lField: TField;

  procedure Check(const aWhat: string; const aValue: UnicodeString);
  begin
    FSeen:='';
    lField.AsUnicodeString:=aValue;
    AssertEquals(aWhat+': value seen by OnValidate',aValue,FSeen);
    AssertEquals(aWhat+': value',aValue,lField.AsUnicodeString);
  end;

begin
  lData:=TMemDataset.Create(nil);
  try
    lData.FieldDefs.Add('L',ftWideString,9000);
    lData.CreateTable;
    lData.Open;
    lField:=lData.FieldByName('L');
    AssertTrue('DataSize larger than dsMaxStringSize',lField.DataSize>dsMaxStringSize);
    lField.OnValidate:=@DoValidate;
    lData.Append;
    Check('Short value','abc');
    Check('Value of the field size',StringOfChar(WideChar('x'),lField.Size));
    lData.Post;
    AssertEquals('Value after Post',StringOfChar(WideChar('x'),lField.Size),lField.AsUnicodeString);
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.DoValidateBuffer(Sender: TField);
var
  lBuffer: TValueBuffer;
begin
  lBuffer:=nil;
  SetLength(lBuffer,Sender.DataSize);
  if Sender.GetData(lBuffer) then
    FValidated:=IntToStr(PLongint(lBuffer)^)
  else
    FValidated:='null';
end;

procedure TTestLocalDatasets.TestValueBuffer;
var
  lData: TBufDataset;
  lMem: TMemDataset;
  lField, lDate: TField;
  lBuffer, lNil: TValueBuffer;
begin
  lNil:=nil;
  lBuffer:=nil;
  lData:=TBufDataset.Create(nil);
  try
    lData.FieldDefs.Add('N',ftInteger);
    lData.FieldDefs.Add('D',ftDateTime);
    lData.CreateDataset;
    lData.Append;
    lField:=lData.FieldByName('N');
    lField.OnValidate:=@DoValidateBuffer;
    SetLength(lBuffer,lField.DataSize);
    AssertFalse('null',lField.GetData(lBuffer));
    PLongint(lBuffer)^:=1234;
    lField.SetData(lBuffer);
    AssertEquals('value',1234,lField.AsInteger);
    AssertEquals('value in OnValidate','1234',FValidated);
    PLongint(lBuffer)^:=0;
    AssertTrue('not null',lField.GetData(lBuffer));
    AssertEquals('value read',1234,PLongint(lBuffer)^);
    AssertTrue('not null, without a buffer',lField.GetData(lNil));
    // The methods of the dataset
    PLongint(lBuffer)^:=5678;
    lData.SetFieldData(lField,lBuffer);
    AssertEquals('value set by the dataset',5678,lField.AsInteger);
    PLongint(lBuffer)^:=0;
    AssertTrue('not null in the dataset',lData.GetFieldData(lField,lBuffer));
    AssertEquals('value read from the dataset',5678,PLongint(lBuffer)^);
    // A buffer that is only validated
    PLongint(lBuffer)^:=9;
    lField.Validate(lBuffer);
    AssertEquals('Validate','9',FValidated);
    AssertEquals('value after Validate',5678,lField.AsInteger);
    lField.SetData(lNil);
    AssertTrue('null after nil',lField.IsNull);
    AssertEquals('null in OnValidate','null',FValidated);
    // A date in the format of TField
    lDate:=lData.FieldByName('D');
    SetLength(lBuffer,lDate.DataSize);
    PDateTime(lBuffer)^:=EncodeDate(2024,2,29);
    lDate.SetData(lBuffer,False);
    AssertEquals('date',EncodeDate(2024,2,29),lDate.AsDateTime,0);
    PDateTime(lBuffer)^:=0;
    AssertTrue('date is not null',lDate.GetData(lBuffer,False));
    AssertEquals('date read',EncodeDate(2024,2,29),PDateTime(lBuffer)^,0);
  finally
    lData.Free;
  end;
  // A TMemDataset stores a date in another format
  lMem:=TMemDataset.Create(nil);
  try
    lMem.FieldDefs.Add('D',ftDateTime);
    lMem.CreateTable;
    lMem.Open;
    lMem.Append;
    lDate:=lMem.Fields[0];
    AssertFalse('converted date is null',lDate.GetData(lNil,False));
    lDate.SetData(lBuffer,False);
    AssertEquals('converted date',EncodeDate(2024,2,29),lDate.AsDateTime,0);
    PDateTime(lBuffer)^:=0;
    AssertTrue('converted date is not null',lDate.GetData(lBuffer,False));
    AssertEquals('converted date read',EncodeDate(2024,2,29),PDateTime(lBuffer)^,0);
    AssertTrue('converted date without a buffer',lDate.GetData(lNil,False));
    lDate.SetData(lNil,False);
    AssertTrue('converted date after nil',lDate.IsNull);
  finally
    lMem.Free;
  end;
end;

procedure TTestLocalDatasets.TestValueBufferOverride;
var
  lData: TValueBufferDataset;
  lBuffer: TValueBuffer;
begin
  lBuffer:=nil;
  lData:=TValueBufferDataset.Create(nil);
  try
    lData.FieldDefs.Add('N',ftInteger);
    lData.CreateDataset;
    lData.Append;
    SetLength(lBuffer,SizeOf(Longint));
    PLongint(lBuffer)^:=1234;
    lData.Fields[0].SetData(lBuffer);
    AssertEquals('writes',1,lData.Writes);
    AssertTrue('not null',lData.Fields[0].GetData(lBuffer));
    AssertEquals('reads',1,lData.Reads);
    AssertEquals('value',1234,lData.Fields[0].AsInteger);
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestUnsignedAutoIncField;
var
  lData: TBufDataset;
  lField: TUnsignedAutoIncField;
  lParam: TParam;
begin
  lParam:=nil;
  lData:=TBufDataset.Create(nil);
  try
    lField:=TUnsignedAutoIncField.Create(lData);
    lField.FieldName:='ID';
    lField.DataSet:=lData;
    AssertTrue('data type',lField.DataType=ftAutoInc);
    lData.CreateDataset;
    lData.Append;
    lData.Post;
    AssertEquals('first value','1',lField.AsString);
    lData.Edit;
    lField.AsLargeInt:=4294967295;
    lData.Post;
    AssertEquals('highest value',4294967295,lField.AsLargeInt);
    AssertEquals('highest value as text','4294967295',lField.AsString);
    lParam:=TParam.Create(nil);
    lParam.AssignFromField(lField);
    AssertEquals('highest value in a parameter','4294967295',lParam.AsString);
    lParam.Clear;
    lParam.AssignFieldValue(lField,lField.Value);
    AssertTrue('data type of the parameter',lParam.DataType=ftLongWord);
    AssertEquals('highest value in the parameter of an update',4294967295,lParam.AsLargeInt);
    lData.Edit;
    lField.AsLargeInt:=1;
    lParam.AssignToField(lField);
    AssertEquals('highest value from a parameter',4294967295,lField.AsLargeInt);
  finally
    lParam.Free;
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestWideStringDataConvert;
var
  lData: TMemDataset;
  lShort, lLong: TField;

  procedure CheckStore(aField: TField);
  var
    lValue: UnicodeString;
  begin
    lValue:=StringOfChar(WideChar('z'),aField.Size+5000);
    aField.AsUnicodeString:=lValue;
    AssertEquals(aField.FieldName+': value truncated to Size',Copy(lValue,1,aField.Size),aField.AsUnicodeString);
  end;

begin
  lData:=TMemDataset.Create(nil);
  try
    lData.FieldDefs.Add('S',ftWideString,10);
    lData.FieldDefs.Add('L',ftWideString,9000);
    lData.CreateTable;
    lData.Open;
    lShort:=lData.FieldByName('S');
    lLong:=lData.FieldByName('L');
    AssertTrue('S fits dsMaxStringSize',lShort.DataSize<=dsMaxStringSize);
    AssertTrue('L exceeds dsMaxStringSize',lLong.DataSize>dsMaxStringSize);
    CheckConvert(lData,lShort,True,'S to native');
    CheckConvert(lData,lShort,False,'S from native');
    CheckConvert(lData,lLong,True,'L to native');
    CheckConvert(lData,lLong,False,'L from native');
    lData.Append;
    CheckStore(lShort);
    CheckStore(lLong);
    lData.Post;
    AssertEquals('S after Post',StringOfChar(WideChar('z'),lShort.Size),lShort.AsUnicodeString);
    AssertEquals('L after Post',StringOfChar(WideChar('z'),lLong.Size),lLong.AsUnicodeString);
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestFixedWideCharDataConvert;
var
  lData: TMemDataset;
  lShort, lLong: TField;

  procedure CheckStore(aField: TField);
  var
    lValue: UnicodeString;
  begin
    AssertEquals(aField.FieldName+': field class',TWideStringField,aField.ClassType);
    AssertTrue(aField.FieldName+': data type',aField.DataType=ftFixedWideChar);
    aField.AsUnicodeString:='abc';
    AssertEquals(aField.FieldName+': short value','abc',aField.AsUnicodeString);
    lValue:=StringOfChar(WideChar('z'),aField.Size+50);
    aField.AsUnicodeString:=lValue;
    AssertEquals(aField.FieldName+': value truncated to Size',Copy(lValue,1,aField.Size),aField.AsUnicodeString);
  end;

begin
  lData:=TMemDataset.Create(nil);
  try
    lData.FieldDefs.Add('S',ftFixedWideChar,10);
    lData.FieldDefs.Add('L',ftFixedWideChar,9000);
    lData.CreateTable;
    lData.Open;
    lShort:=lData.FieldByName('S');
    lLong:=lData.FieldByName('L');
    AssertTrue('S fits dsMaxStringSize',lShort.DataSize<=dsMaxStringSize);
    AssertTrue('L exceeds dsMaxStringSize',lLong.DataSize>dsMaxStringSize);
    lData.Append;
    CheckStore(lShort);
    CheckStore(lLong);
    lData.Post;
    AssertEquals('S after Post',StringOfChar(WideChar('z'),lShort.Size),lShort.AsUnicodeString);
    AssertEquals('L after Post',StringOfChar(WideChar('z'),lLong.Size),lLong.AsUnicodeString);
    CheckConvert(lData,lShort,True,'S to native');
    CheckConvert(lData,lShort,False,'S from native');
    CheckConvert(lData,lLong,True,'L to native');
    CheckConvert(lData,lLong,False,'L from native');
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestFMTBCDAsCurrency;
const
  cScales: array[0..3] of Integer = (0, 2, 4, 6);
var
  lData: TBufDataset;
  lDef: TFieldDef;
  lField: TField;
  i: Integer;

  procedure Store(aValue: Currency);
  begin
    lField.Clear;
    lField.AsCurrency:=aValue;
    AssertFalse(lField.FieldName+': not empty after storing '+CurrToStr(aValue),lField.IsNull);
    AssertEquals(lField.FieldName+': value',aValue,lField.AsCurrency);
  end;

begin
  lData:=TBufDataset.Create(nil);
  try
    for i:=Low(cScales) to High(cScales) do
      begin
      lDef:=lData.FieldDefs.AddFieldDef;
      lDef.Name:='F'+IntToStr(cScales[i]);
      lDef.DataType:=ftFmtBCD;
      lDef.Precision:=12;
      lDef.Size:=cScales[i];
      end;
    lData.CreateDataset;
    lData.Open;
    lData.Append;
    for i:=Low(cScales) to High(cScales) do
      begin
      lField:=lData.FieldByName('F'+IntToStr(cScales[i]));
      Store(12.25);
      Store(2);
      if cScales[i]=6 then
        AssertEquals(lField.FieldName+': AsString','2',lField.AsString);
      Store(0);
      Store(-1.5);
      end;
    lData.Post;
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestLongWordNullAsString;
var
  lData: TBufDataset;
  lField: TField;
begin
  lData:=TBufDataset.Create(nil);
  try
    { a persistent field, so that it outlives Close }
    lField:=TLongWordField.Create(lData);
    lField.FieldName:='W';
    lField.DataSet:=lData;
    lData.CreateDataset;
    lData.Append;
    AssertTrue('null in a new record',lField.IsNull);
    AssertEquals('AsString of null','',lField.AsString);
    AssertEquals('AsAnsiString of null','',lField.AsAnsiString);
    lField.AsLongWord:=0;
    AssertEquals('AsString of 0','0',lField.AsString);
    lField.AsLongWord:=High(LongWord);
    AssertEquals('AsString of High(LongWord)','4294967295',lField.AsString);
    lField.Clear;
    AssertEquals('AsString after Clear','',lField.AsString);
    lData.Post;
    lData.Close;
    AssertEquals('AsString of a closed dataset''s field','',lField.AsString);
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestParamWideMemo;
const
  cFirst: UnicodeString = 'a'#$0101'b';
  cSecond: UnicodeString = 'x'#$0103;
var
  lData: TBufDataset;
  lField: TField;
  lParam: TParam;
begin
  lData:=TBufDataset.Create(nil);
  lParam:=TParam.Create(nil);
  try
    lData.FieldDefs.Add('W',ftWideMemo);
    lData.CreateDataset;
    lData.Open;
    lField:=lData.FieldByName('W');
    AssertTrue('The field is a wide memo',lField.DataType=ftWideMemo);
    lData.Append;
    lField.AsWideString:=cFirst;
    lData.Post;
    lParam.AssignFromField(lField);
    AssertEquals('AssignFromField: text',cFirst,lParam.AsWideString);
    AssertTrue('AssignFromField: type',lParam.DataType=ftWideString);
    lParam.DataType:=ftWideMemo;
    lParam.Value:=cSecond;
    lData.Edit;
    lParam.AssignToField(lField);
    lData.Post;
    AssertEquals('AssignToField: text',cSecond,lField.AsWideString);
  finally
    lParam.Free;
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestNullParamToField;
var
  lData: TMemDataset;
  lParam: TParam;
  lRaised: Boolean;

  procedure CheckNull(const aName: string; aType: TFieldType);
  begin
    lParam.DataType:=aType;
    lParam.Value:=Null;
    lData.FieldByName(aName).Assign(lParam);
    AssertTrue(aName+' after Assign of a Null parameter',lData.FieldByName(aName).IsNull);
  end;

begin
  lData:=TMemDataset.Create(nil);
  lParam:=TParam.Create(nil);
  try
    lData.FieldDefs.Add('I',ftInteger);
    lData.FieldDefs.Add('B',ftBoolean);
    lData.FieldDefs.Add('D',ftDateTime);
    lData.FieldDefs.Add('S',ftString,10);
    lData.CreateTable;
    lData.Open;
    lData.AppendRecord([5,True,Now,'x']);
    lData.Edit;
    CheckNull('I',ftInteger);
    CheckNull('B',ftBoolean);
    CheckNull('D',ftDateTime);
    CheckNull('S',ftString);
    // a cleared parameter is not Null, but empty
    lParam.DataType:=ftInteger;
    lParam.Clear;
    lData.FieldByName('I').Assign(lParam);
    AssertFalse('I after Assign of a cleared parameter',lData.FieldByName('I').IsNull);
    lParam.AsInteger:=7;
    lData.FieldByName('I').Assign(lParam);
    AssertEquals('I after Assign of a parameter with a value',7,lData.FieldByName('I').AsInteger);
    // the type of the parameter still decides
    lParam.DataType:=ftDataSet;
    lParam.Value:=Null;
    lData.FieldByName('I').Assign(lParam);
    AssertEquals('I after Assign of a Null dataset parameter',7,lData.FieldByName('I').AsInteger);
    lParam.DataType:=ftUnknown;
    lParam.Value:=Null;
    lRaised:=False;
    try
      lData.FieldByName('I').Assign(lParam);
    except
      on E: EDatabaseError do
        lRaised:=True;
    end;
    AssertTrue('A Null parameter without a type is refused',lRaised);
    lData.Cancel;
  finally
    lParam.Free;
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestSdfClearField;
var
  lData: TSdfDataSet;
  lLines: TStringList;
  lFileName: string;
begin
  lFileName:=GetTempFileName;
  lLines:=TStringList.Create;
  try
    lLines.Add('x,1');
    lLines.SaveToFile(lFileName);
  finally
    lLines.Free;
  end;
  lData:=TSdfDataSet.Create(nil);
  try
    lData.Schema.Add('S');
    lData.Schema.Add('N');
    lData.FileName:=lFileName;
    lData.Open;
    AssertEquals('The field before Clear','x',lData.FieldByName('S').AsString);
    lData.Edit;
    lData.FieldByName('S').Clear;
    AssertTrue('The field after Clear',lData.FieldByName('S').IsNull);
    lData.Post;
    AssertTrue('The field after Post',lData.FieldByName('S').IsNull);
    lData.Delete;
    AssertTrue('No record',lData.IsEmpty);
    lData.FieldByName('S').NewValue:=Null;
    lData.Close;
  finally
    lData.Free;
    DeleteFile(lFileName);
  end;
end;

procedure TTestLocalDatasets.TestUpdateErrorMessage;

  procedure Check(const aNative, aContext: string);
  var
    lError: EUpdateError;
  begin
    lError:=EUpdateError.Create(aNative,aContext,1,2,nil);
    try
      AssertEquals('Message of "'+aNative+'"',aNative,lError.Message);
      AssertEquals('Context',aContext,lError.Context);
      AssertEquals('ErrorCode',1,lError.ErrorCode);
      AssertEquals('PreviousError',2,lError.PreviousError);
    finally
      lError.Free;
    end;
  end;

begin
  Check('bad %s value','ctx');
  Check('100% done %d','');
end;

procedure TTestLocalDatasets.TestDatasetUpdateErrorMessage;
var
  lData: TUpdateErrorDataset;
  lError, lPrevious: EUpdateError;
begin
  lData:=TUpdateErrorDataset.Create(nil);
  try
    lError:=lData.PSGetUpdateException(Exception.Create('50% %s off'),nil);
    try
      AssertEquals('Message without a previous error','50% %s off',lError.Message);
    finally
      lError.Free;
    end;
    lPrevious:=EUpdateError.Create('previous','',7,0,nil);
    try
      lError:=lData.PSGetUpdateException(Exception.Create('25% %d more'),lPrevious);
      try
        AssertEquals('Message with a previous error','25% %d more',lError.Message);
        AssertEquals('PreviousError is the ErrorCode of the previous error',7,lError.PreviousError);
      finally
        lError.Free;
      end;
    finally
      lPrevious.Free;
    end;
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestQueryUpdateErrorMessage;
var
  lQuery: TUpdateErrorQuery;
  lError: EUpdateError;
begin
  lQuery:=TUpdateErrorQuery.Create(nil);
  try
    lError:=lQuery.PSGetUpdateException(Exception.Create('x %d y'),nil);
    try
      AssertEquals('Message',Format(SOnUpdateError,['x %d y']),lError.Message);
      AssertEquals('Context','x %d y',lError.Context);
    finally
      lError.Free;
    end;
  finally
    lQuery.Free;
  end;
end;

procedure TTestLocalDatasets.TestFailedLocateLookup;
var
  lData: TBufDataset;
  lUsed: PtrUInt;
  i: Integer;
begin
  lData:=NewBufDataset;
  try
    CheckAfter('Locate with a key the field cannot take',FailedLocate(lData),lData,dsBrowse);
    AssertTrue('Locate after the failed one',lData.Locate('N',2,[]));
    CheckAfter('Lookup with a key the field cannot take',FailedLookup(lData),lData,dsBrowse);
    AssertEquals('Lookup after the failed one',1,Integer(lData.Lookup('N',1,'N')));
    FailedLocate(lData);
    FailedLookup(lData);
    lUsed:=GetHeapStatus.TotalAllocated;
    for i:=1 to 10 do
      begin
      FailedLocate(lData);
      FailedLookup(lData);
      end;
    AssertEquals('Memory left behind by failed calls',0,Int64(GetHeapStatus.TotalAllocated)-Int64(lUsed));
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestLocateInFilterEvent;
var
  lData: TBufDataset;
  i: Integer;
begin
  lData:=NewBufDataset;
  try
    lData.Last;
    for i:=3 to 100 do
      begin
      lData.Append;
      lData.FieldByName('N').AsInteger:=i;
      lData.Post;
      end;
    lData.First;
    FRefuse:=False;
    lData.OnFilterRecord:=@DoFilterRecord;
    lData.Filtered:=True;
    FTryLocate:=True;
    FLocateRaised:=False;
    FSeenBefore:=-1;
    FSeenAfter:=-2;
    while not lData.EOF do
      lData.Next;
    AssertFalse('The filter event ran while scrolling',FTryLocate);
    AssertTrue('Locate in the filter event raised',FLocateRaised);
    AssertEquals('Record seen by the filter event after the failed Locate',FSeenBefore,FSeenAfter);
    CheckAfter('Locate in a filter event',True,lData,dsBrowse);
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestBufDatasetFilterRaises;
var
  lData: TBufDataset;
begin
  lData:=NewBufDataset;
  try
    CheckFilterRaises('TBufDataset',lData);
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestDbfFilterRaises;
var
  lData: TDbf;
begin
  lData:=TDbf.Create(nil);
  try
    lData.Storage:=stoMemory;
    lData.TableName:='testfilter';
    lData.FieldDefs.Add('N',ftInteger);
    lData.CreateTable;
    lData.Open;
    lData.Append;
    lData.FieldByName('N').AsInteger:=1;
    lData.Post;
    lData.Append;
    lData.FieldByName('N').AsInteger:=2;
    lData.Post;
    lData.First;
    CheckFilterRaises('TDbf',lData);
    lData.Close;
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.CheckTextFile(aData: TFixedFormatDataSet; const aLine, aChangedLine: string);
var
  lLines: TStringList;
  lFileName: string;
begin
  lFileName:=GetTempFileName;
  lLines:=TStringList.Create;
  try
    lLines.Add(aLine);
    lLines.SaveToFile(lFileName);
    aData.Schema.Add('A=3');
    aData.Schema.Add('B=6');
    aData.Schema.Add('C=2');
    aData.FileName:=lFileName;
    // a character has one byte, whatever the code page of the system is
    aData.CodePage:='windows-1252';
    aData.Open;
    AssertEquals('Field A','a1',aData.FieldByName('A').AsString);
    AssertEquals('Field B','b12345',aData.FieldByName('B').AsString);
    AssertEquals('Field C','c1',aData.FieldByName('C').AsString);
    aData.Edit;
    aData.FieldByName('B').AsString:='new';
    aData.Post;
    AssertEquals('Field B after Post','new',aData.FieldByName('B').AsString);
    AssertEquals('Field C after Post','c1',aData.FieldByName('C').AsString);
    aData.Close;
    lLines.LoadFromFile(lFileName);
    AssertEquals('The line in the file',aChangedLine,lLines[0]);
  finally
    lLines.Free;
    DeleteFile(lFileName);
  end;
end;

procedure TTestLocalDatasets.TestSdfFields;
var
  lData: TSdfDataSet;
begin
  lData:=TSdfDataSet.Create(nil);
  try
    CheckTextFile(lData,'a1,b12345,c1','a1,new,c1');
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestFixedFormatFields;
var
  lData: TFixedFormatDataSet;
begin
  lData:=TFixedFormatDataSet.Create(nil);
  try
    CheckTextFile(lData,'a1 b12345c1','a1 new   c1');
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestADTFieldDefSize;
var
  lData: TBufDataset;
  lADT: TADTField;

  function AddField(aClass: TFieldClass; const aName: string): TField;
  begin
    Result:=aClass.Create(lData);
    Result.FieldName:=aName;
  end;

var
  lName: string;
  lChild: TField;
begin
  lData:=TBufDataset.Create(nil);
  try
    AddField(TIntegerField,'ID').DataSet:=lData;
    lADT:=TADTField(AddField(TADTField,'ADDR'));
    lADT.DataSet:=lData;
    lADT.Size:=5;
    for lName in ['Street','City'] do
      begin
      lChild:=AddField(TStringField,lName);
      lChild.Size:=10;
      lChild.ParentField:=lADT;
      end;
    lData.CreateDataset;
    AssertEquals('Size of the field',2,lADT.Size);
    AssertEquals('Size of the created definition',5,lData.FieldDefs[1].Size);
    AssertEquals('Child definitions',2,lData.FieldDefs[1].ChildDefs.Count);
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestMemDatasetDataSize;
var
  lData: TMemDataset;
  lField: TField;
  lStream: TStringStream;
begin
  lData:=TMemDataset.Create(nil);
  try
    lData.FieldDefs.Add('W',ftWord);
    lData.FieldDefs.Add('S',ftSmallint);
    lData.FieldDefs.Add('B',ftByte);
    lData.FieldDefs.Add('T',ftString,5);
    lData.CreateTable;
    lData.Open;
    lData.AppendRecord([65535,-2,200,'abc']);
    CheckDataSize(lData.FieldByName('W'),'1','65535');
    CheckDataSize(lData.FieldByName('S'),'1','-2');
    CheckDataSize(lData.FieldByName('B'),'1','200');
    CheckDataSize(lData.FieldByName('T'),'12345','abc');
    // The bytes behind the buffers were not copied into the record
    lStream:=TStringStream.Create('');
    try
      lData.SaveToStream(lStream);
      AssertEquals('Bytes from behind a buffer in the record',0,Pos(StringOfChar(AnsiChar(cFill),2),lStream.DataString));
    finally
      lStream.Free;
    end;
  finally
    lData.Free;
  end;
  // A field that is smaller than its place in the record
  lData:=TMemDataset.Create(nil);
  try
    lData.FieldDefs.Add('T',ftString,10);
    lData.CreateTable;
    lData.Open;
    lData.AppendRecord(['abcdefghij']);
    lData.Close;
    lField:=TStringField.Create(lData);
    lField.FieldName:='T';
    lField.Size:=5;
    lField.DataSet:=lData;
    lData.Open;
    AssertEquals('Value cut to the smaller field','abcde',lField.AsString);
    lData.Edit;
    lField.AsString:='12345';
    lData.Post;
    AssertEquals('Value of the smaller field','12345',lField.AsString);
    lData.Close;
    lField.Free;
    lData.Open;
    AssertEquals('Value in the record','12345',lData.FieldByName('T').AsString);
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestJSONDatasetDataSize;
var
  lData: TExtJSJSONObjectDataSet;
  lRow: TJSONObject;
begin
  lData:=TExtJSJSONObjectDataSet.Create(nil);
  try
    lData.FieldDefs.Add('W',ftWord);
    lData.FieldDefs.Add('S',ftSmallint);
    lData.FieldDefs.Add('T',ftString,5);
    lData.FieldDefs.Add('U',ftWideString,5);
    lData.Rows:=GetJSON('[{"W":65535,"S":-2,"T":"abcdefghij","U":"abcdefghij"},{"T":"ab","U":"ab"},{"T":"","U":""}]') as TJSONArray;
    lData.Open;
    CheckDataSize(lData.FieldByName('W'),'1','65535');
    CheckDataSize(lData.FieldByName('S'),'1','-2');
    CheckDataSize(lData.FieldByName('T'),'xy','abcde');
    CheckDataSize(lData.FieldByName('U'),'xy','abcde');
    lRow:=lData.Rows.Objects[0];
    AssertEquals('W in the JSON data',65535,lRow.Integers['W']);
    AssertEquals('S in the JSON data',-2,lRow.Integers['S']);
    lData.Edit;
    lData.FieldByName('T').AsString:='xy';
    lData.FieldByName('U').AsString:='xy';
    lData.Post;
    lRow:=lData.Rows.Objects[0];
    AssertEquals('T in the JSON data','xy',lRow.Strings['T']);
    AssertEquals('U in the JSON data','xy',lRow.Strings['U']);
    lData.Next;
    CheckDataSize(lData.FieldByName('T'),'xy','ab');
    CheckDataSize(lData.FieldByName('U'),'xy','ab');
    lData.Next;
    CheckDataSize(lData.FieldByName('T'),'xy','');
    CheckDataSize(lData.FieldByName('U'),'xy','');
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestSdfFilterRaises;
var
  lData: TSdfDataSet;
  lLines: TStringList;
  lFileName: string;
begin
  lFileName:=GetTempFileName;
  lLines:=TStringList.Create;
  try
    lLines.Add('1');
    lLines.Add('2');
    lLines.SaveToFile(lFileName);
  finally
    lLines.Free;
  end;
  lData:=TSdfDataSet.Create(nil);
  try
    lData.Schema.Add('N');
    lData.FileName:=lFileName;
    lData.Open;
    CheckFilterRaises('TSdfDataSet',lData);
    lData.Close;
  finally
    lData.Free;
    DeleteFile(lFileName);
  end;
end;

procedure TTestLocalDatasets.TestLoadTruncatedStream;
var
  lData, lLoaded: TBufDataset;
  lStream: TMemoryStream;
  lRaised: Boolean;
begin
  lLoaded:=nil;
  lStream:=TMemoryStream.Create;
  try
    lData:=NewBufDataset;
    try
      lData.SaveToStream(lStream,dfBinary);
    finally
      lData.Free;
    end;
    lStream.Size:=lStream.Size-3;
    lStream.Position:=0;
    lLoaded:=TBufDataset.Create(nil);
    lRaised:=False;
    try
      lLoaded.LoadFromStream(lStream,dfBinary);
    except
      on E: EReadError do
        lRaised:=True;
    end;
    CheckAfter('LoadFromStream of a stream that ends early',lRaised,lLoaded,dsInactive);
    lStream.Clear;
    lData:=NewBufDataset;
    try
      lData.SaveToStream(lStream,dfBinary);
    finally
      lData.Free;
    end;
    lStream.Position:=0;
    lLoaded.LoadFromStream(lStream,dfBinary);
    AssertEquals('Records after loading a complete stream',2,lLoaded.RecordCount);
  finally
    lLoaded.Free;
    lStream.Free;
  end;
end;

procedure TTestLocalDatasets.TestApplyUpdatesResyncRaises;
var
  lData: TResyncDataset;
  lRaised: Boolean;
begin
  lData:=TResyncDataset.Create(nil);
  try
    FillDataset(lData);
    lData.Refuse:=True;
    lRaised:=False;
    try
      lData.ApplyUpdates;
    except
      on E: EResyncRefused do
        lRaised:=True;
    end;
    CheckAfter('ApplyUpdates whose resync raises',lRaised,lData,dsBrowse);
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.DoRefuseRecord(DataSet: TDataSet);
begin
  raise EFilterRefused.Create('Refused');
end;

procedure TTestLocalDatasets.DoCountCancel(DataSet: TDataSet);
begin
  Inc(FCancelEvents);
end;

procedure TTestLocalDatasets.TestInsertRaises;
type
  TInsertKind = (ikInsert,ikAppend,ikInsertRecord,ikAppendRecord);

  procedure CheckDataset(aData: TDataSet);

    procedure TryInsert(const aWhat: string; aKind: TInsertKind; const aValues: array of const; aClass: ExceptClass;
      aCount: Integer = 2);
    var
      lClass: TClass;
    begin
      lClass:=nil;
      if aCount>0 then
        aData.First;
      FCancelEvents:=0;
      try
        case aKind of
          ikInsert: aData.Insert;
          ikAppend: aData.Append;
          ikInsertRecord: aData.InsertRecord(aValues);
          ikAppendRecord: aData.AppendRecord(aValues);
        end;
      except
        on E: Exception do
          lClass:=E.ClassType;
      end;
      AssertTrue(aData.ClassName+', '+aWhat+': the exception of the failure',(lClass<>nil) and lClass.InheritsFrom(aClass));
      AssertTrue(aData.ClassName+', '+aWhat+': browse state',aData.State=dsBrowse);
      AssertEquals(aData.ClassName+', '+aWhat+': events of Cancel',0,FCancelEvents);
      AssertEquals(aData.ClassName+', '+aWhat+': records',aCount,aData.RecordCount);
      AssertEquals(aData.ClassName+', '+aWhat+': empty',aCount=0,aData.IsEmpty);
      if aCount>0 then
        begin
        aData.First;
        AssertEquals(aData.ClassName+', '+aWhat+': first record',1,aData.FieldByName('N').AsInteger);
        aData.Next;
        AssertEquals(aData.ClassName+', '+aWhat+': second record',2,aData.FieldByName('N').AsInteger);
        end;
    end;

  begin
    aData.BeforeCancel:=@DoCountCancel;
    aData.AfterCancel:=@DoCountCancel;
    TryInsert('AppendRecord in an empty dataset',ikAppendRecord,['text'],EDatabaseError,0);
    aData.OnNewRecord:=@DoRefuseRecord;
    TryInsert('Insert in an empty dataset, OnNewRecord raises',ikInsert,[],EFilterRefused,0);
    aData.OnNewRecord:=nil;
    aData.AppendRecord([1,'a']);
    aData.AppendRecord([2,'b']);
    TryInsert('AppendRecord, the first value is refused',ikAppendRecord,['text'],EDatabaseError);
    TryInsert('InsertRecord, the last value is refused',ikInsertRecord,[3,'c','text'],EDatabaseError);
    aData.BeforePost:=@DoRefuseRecord;
    TryInsert('AppendRecord, BeforePost raises',ikAppendRecord,[3,'c'],EFilterRefused);
    TryInsert('InsertRecord, BeforePost raises',ikInsertRecord,[3,'c'],EFilterRefused);
    aData.BeforePost:=nil;
    aData.AfterInsert:=@DoRefuseRecord;
    TryInsert('AppendRecord, AfterInsert raises',ikAppendRecord,[3,'c'],EFilterRefused);
    aData.AfterInsert:=nil;
    aData.OnNewRecord:=@DoRefuseRecord;
    TryInsert('Insert, OnNewRecord raises',ikInsert,[],EFilterRefused);
    TryInsert('Append, OnNewRecord raises',ikAppend,[],EFilterRefused);
    TryInsert('AppendRecord, OnNewRecord raises',ikAppendRecord,[3,'c'],EFilterRefused);
    aData.OnNewRecord:=nil;
    // an edited record that cannot be posted stays in edit
    aData.First;
    aData.Edit;
    aData.FieldByName('S').AsString:='x';
    aData.BeforePost:=@DoRefuseRecord;
    try
      aData.AppendRecord([3,'c']);
    except
      on E: EFilterRefused do;
    end;
    aData.BeforePost:=nil;
    AssertTrue(aData.ClassName+', the edited record is kept',aData.State=dsEdit);
    AssertEquals(aData.ClassName+', its value','x',aData.FieldByName('S').AsString);
    aData.Cancel;
    AssertEquals(aData.ClassName+', events of Cancel itself',2,FCancelEvents);
    // so does a new record
    aData.Insert;
    aData.FieldByName('S').AsString:='y';
    aData.BeforePost:=@DoRefuseRecord;
    try
      aData.AppendRecord([3,'c']);
    except
      on E: EFilterRefused do;
    end;
    aData.BeforePost:=nil;
    AssertTrue(aData.ClassName+', the new record is kept',aData.State=dsInsert);
    AssertEquals(aData.ClassName+', its value','y',aData.FieldByName('S').AsString);
    aData.Cancel;
  end;

var
  lMem: TMemDataset;
  lBuf: TBufDataset;
begin
  lMem:=TMemDataset.Create(nil);
  try
    lMem.FieldDefs.Add('N',ftInteger);
    lMem.FieldDefs.Add('S',ftString,10);
    lMem.FieldDefs.Add('M',ftInteger);
    lMem.CreateTable;
    lMem.Open;
    CheckDataset(lMem);
  finally
    lMem.Free;
  end;
  lBuf:=TBufDataset.Create(nil);
  try
    lBuf.FieldDefs.Add('N',ftInteger);
    lBuf.FieldDefs.Add('S',ftString,10);
    lBuf.FieldDefs.Add('M',ftInteger);
    lBuf.CreateDataset;
    CheckDataset(lBuf);
  finally
    lBuf.Free;
  end;
end;

procedure TTestLocalDatasets.TestInsertRaisesUniDirectional;
var
  lData: TNumberDataset;

  procedure CheckRest(const aWhat: string);
  begin
    AssertTrue(aWhat+': browse state',lData.State=dsBrowse);
    AssertFalse(aWhat+': empty',lData.IsEmpty);
    AssertFalse(aWhat+': EOF',lData.EOF);
    lData.Next;
    AssertEquals(aWhat+': the next record',2,lData.FieldByName('N').AsInteger);
    lData.Next;
    AssertEquals(aWhat+': the last record',3,lData.FieldByName('N').AsInteger);
    lData.Next;
    AssertTrue(aWhat+': EOF after the last record',lData.EOF);
  end;

begin
  lData:=TNumberDataset.Create(nil);
  try
    lData.Open;
    lData.Insert;
    lData.Cancel;
    AssertTrue('Cancel in an empty dataset: empty',lData.IsEmpty);
    lData.Close;
    lData.FCount:=3;
    lData.Open;
    AssertEquals('The first record',1,lData.FieldByName('N').AsInteger);
    lData.OnNewRecord:=@DoRefuseRecord;
    try
      lData.Insert;
      Fail('Insert did not raise');
    except
      on E: EFilterRefused do;
    end;
    CheckRest('Insert, OnNewRecord raises');
    lData.Close;
    lData.OnNewRecord:=nil;
    lData.Open;
    lData.Insert;
    lData.Cancel;
    CheckRest('Cancel');
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestGetDetailDataSets;
var
  lMaster, lA, lB, lC: TBufDataset;
  lDbf: TDbf;
  lSource1, lSource2: TDataSource;
  lField: TDataSetField;
  lLinks: array[0..3] of TDataLink;
  lLink: TDataLink;
  lList: TList;
  lOwner: TComponent;

  function NewDataset(const aName: string): TBufDataset;
  begin
    Result:=TBufDataset.Create(lOwner);
    Result.Name:=aName;
  end;

  function NewSource: TDataSource;
  begin
    Result:=TDataSource.Create(lOwner);
    Result.DataSet:=lMaster;
  end;

  procedure CheckDetails(const aWhat, aExpected: string);
  var
    lNames: string;
    i: Integer;
  begin
    lMaster.GetDetailDataSets(lList);
    lNames:='';
    for i:=0 to lList.Count-1 do
      lNames:=lNames+TDataSet(lList[i]).Name;
    AssertEquals(aWhat,aExpected,lNames);
  end;

begin
  FillChar(lLinks,SizeOf(lLinks),0);
  lOwner:=TComponent.Create(nil);
  lList:=TList.Create;
  try
    lMaster:=NewDataset('Master');
    lA:=NewDataset('A');
    lB:=NewDataset('B');
    lC:=NewDataset('C');
    lList.Add(lA);
    CheckDetails('without a data source','');
    lSource1:=NewSource;
    lSource2:=NewSource;
    lLinks[0]:=TDataLink.Create;
    lLinks[1]:=TMasterDataLink.Create(lA);
    lLinks[2]:=TMasterDataLink.Create(lB);
    lLinks[3]:=TMasterDataLink.Create(lC);
    lLinks[0].DataSource:=lSource1;
    CheckDetails('a link that is no detail link','');
    lLinks[1].DataSource:=lSource1;
    lLinks[2].DataSource:=lSource1;
    lLinks[3].DataSource:=lSource2;
    CheckDetails('details of two data sources','CBA');
    lField:=TDataSetField.Create(lMaster);
    lField.FieldName:='NESTED';
    lField.DataSet:=lMaster;
    lB.DataSetField:=lField;
    CheckDetails('B is nested','CA');
    lB.DataSetField:=nil;
    CheckDetails('B is no longer nested','CBA');
    lSource2.DataSet:=nil;
    CheckDetails('the first data source alone','BA');
    lLinks[3].DataSource:=nil;
    lLinks[3].Free;
    lLinks[3]:=TMasterDataLink.Create(lA);
    lLinks[3].DataSource:=lSource1;
    CheckDetails('A is linked twice','ABA');
    // A TDbf has a link of its own
    lDbf:=TDbf.Create(lOwner);
    lDbf.Name:='D';
    lDbf.MasterSource:=lSource1;
    CheckDetails('a TDbf','DABA');
  finally
    for lLink in lLinks do
      lLink.Free;
    lList.Free;
    lOwner.Free;
  end;
end;

procedure TTestLocalDatasets.TestMoveByOntoAddedRecord;
var
  lData: TMemDataset;
  lSource: TDataSource;
  lShort, lFull: TScrollLink;
  i: Integer;

  procedure CheckMove(const aWhat: string; aDistance, aMoved, aRecord: Integer);
  begin
    AssertEquals(aWhat+': MoveBy',aMoved,lData.MoveBy(aDistance));
    AssertEquals(aWhat+': record',aRecord,lData.FieldByName('N').AsInteger);
  end;

  procedure CheckLink(const aWhat: string; aLink: TScrollLink; aFirst, aScrolled: Integer);
  begin
    AssertEquals(aWhat+': first record',aFirst,aLink.First);
    AssertEquals(aWhat+': scrolled',aScrolled,aLink.Scrolled);
  end;

begin
  lData:=TMemDataset.Create(nil);
  lSource:=TDataSource.Create(nil);
  lShort:=TScrollLink.Create;
  lFull:=TScrollLink.Create;
  try
    lData.FieldDefs.Add('N',ftInteger);
    lData.CreateTable;
    lData.Open;
    for i:=1 to 12 do
      lData.AppendRecord([i]);
    // Three of the twelve records pass the filter, so three of the ten record buffers hold one
    FLimit:=3;
    lData.OnFilterRecord:=@DoLimitFilter;
    lData.Filtered:=True;
    lSource.DataSet:=lData;
    lShort.DataSource:=lSource;
    lShort.BufferCount:=5;
    lFull.DataSource:=lSource;
    lFull.BufferCount:=10;
    lData.First;
    lData.Next;
    lData.Next;
    AssertEquals('record before MoveBy',3,lData.FieldByName('N').AsInteger);
    // Every record passes now: the fourth follows the third
    FLimit:=12;
    CheckMove('onto the added record',1,1,4);
    AssertFalse('EOF after the added record',lData.EOF);
    CheckLink('ten buffer link after the added record',lFull,0,0);
    // Five more records leave one record buffer free
    CheckMove('past the five buffer link',5,5,9);
    CheckLink('five buffer link',lShort,4,4);
    CheckLink('ten buffer link',lFull,0,0);
    // The tenth record fills the last buffer, the eleventh shifts the buffers
    CheckMove('into a shift',2,2,11);
    CheckLink('five buffer link after the shift',lShort,5,2);
    CheckLink('ten buffer link after the shift',lFull,0,1);
    CheckMove('to the end',5,1,12);
    AssertTrue('EOF at the end',lData.EOF);
    lData.Prior;
    AssertEquals('record after Prior',11,lData.FieldByName('N').AsInteger);
  finally
    lFull.Free;
    lShort.Free;
    lSource.Free;
    lData.Free;
  end;
end;

function TTestLocalDatasets.NewTypedDataset(const aTypes: array of TFieldType; const aSizes: array of Integer): TBufDataset;
var
  i: Integer;
begin
  Result:=TBufDataset.Create(nil);
  for i:=0 to High(aTypes) do
    Result.FieldDefs.Add('F'+IntToStr(i),aTypes[i],aSizes[i]);
  Result.CreateDataset;
  Result.Append;
end;

const
  cGuid: TGUID = '{01234567-89AB-CDEF-0123-456789ABCDEF}';
  cGuidText = '{01234567-89AB-CDEF-0123-456789ABCDEF}';

function TTestLocalDatasets.GuidRefused(aField: TField; aSet: Boolean): Boolean;
begin
  Result:=False;
  try
    if aSet then
      aField.AsGuid:=cGuid
    else
      aField.AsGuid;
  except
    on E: EDatabaseError do
      Result:=True;
  end;
end;

procedure TTestLocalDatasets.TestFieldAsGuid;
var
  lData: TBufDataset;
  i: Integer;
  lWhat: string;
begin
  lData:=NewTypedDataset(
    [ftGuid, ftString, ftWideString, ftBytes, ftVarBytes, ftBytes, ftVarBytes, ftBytes, ftVarBytes, ftBytes, ftInteger, ftMemo],
    [38,     38,       38,           16,      16,         38,      38,         76,      76,         20,      0,         0]);
  try
    for i:=0 to 8 do
      begin
      lWhat:='field '+IntToStr(i)+', ';
      AssertTrue(lWhat+'null reads as the empty GUID',IsEqualGUID(Default(TGUID),lData.Fields[i].AsGuid));
      lData.Fields[i].AsGuid:=cGuid;
      AssertFalse(lWhat+'null after a value',lData.Fields[i].IsNull);
      AssertEquals(lWhat+'read back',cGuidText,GUIDToString(lData.Fields[i].AsGuid));
      end;
    for i:=0 to 2 do
      AssertEquals('text of field '+IntToStr(i),cGuidText,lData.Fields[i].AsString);
    for i:=3 to 4 do
      begin
      AssertEquals('bytes of field '+IntToStr(i),SizeOf(TGUID),Length(lData.Fields[i].AsBytes));
      AssertTrue('value of the bytes of field '+IntToStr(i),CompareMem(@cGuid,@lData.Fields[i].AsBytes[0],SizeOf(TGUID)));
      end;
    for i:=5 to 6 do
      AssertEquals('text in the 38 bytes of field '+IntToStr(i),cGuidText,string(lData.Fields[i].AsAnsiString));
    for i:=7 to 8 do
      AssertEquals('text in the 76 bytes of field '+IntToStr(i),cGuidText,string(lData.Fields[i].AsUnicodeString));
    AssertEquals('AsGuid of the field class',cGuidText,GUIDToString((lData.Fields[0] as TGuidField).AsGuid));
    lData.Fields[9].AsBytes:=lData.Fields[3].AsBytes;
    lData.Fields[10].AsInteger:=1;
    lData.Fields[11].AsString:=cGuidText;
    for i:=9 to 11 do
      begin
      AssertTrue('field '+IntToStr(i)+' cannot be read',GuidRefused(lData.Fields[i],False));
      AssertTrue('field '+IntToStr(i)+' cannot be set',GuidRefused(lData.Fields[i],True));
      end;
    lData.Fields[1].AsString:='no GUID';
    try
      lData.Fields[1].AsGuid;
      Fail('AsGuid of other text');
    except
      on E: EConvertError do;
    end;
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestParamAsGuid;
var
  lData: TBufDataset;
  lParams: TParams;
  lParam, lOther: TParam;
  lBuffer: array[0..99] of AnsiChar;
begin
  lParams:=TParams.Create(nil);
  lData:=NewTypedDataset([ftGuid,ftString,ftBytes,ftMemo],[38,38,16,0]);
  try
    lParam:=TParam.Create(lParams,ptInput);
    lOther:=TParam.Create(lParams,ptInput);
    AssertTrue('null reads as the empty GUID',IsEqualGUID(Default(TGUID),lParam.AsGuid));
    lParam.AsGuid:=cGuid;
    AssertTrue('data type',lParam.DataType=ftGuid);
    AssertTrue('bound',lParam.Bound);
    AssertEquals('text',cGuidText,lParam.AsString);
    AssertEquals('read back',cGuidText,GUIDToString(lParam.AsGuid));
    // a buffer
    AssertEquals('data size',Length(cGuidText)+1,lParam.GetDataSize);
    lParam.GetData(@lBuffer);
    AssertEquals('buffer',cGuidText,string(PAnsiChar(@lBuffer)));
    lOther.AsGuid:=Default(TGUID);
    lOther.SetData(@lBuffer);
    AssertTrue('data type after SetData',lOther.DataType=ftGuid);
    AssertEquals('value after SetData',cGuidText,lOther.AsString);
    // fields
    lParam.AssignToField(lData.Fields[0]);
    lParam.AssignToField(lData.Fields[1]);
    lParam.AssignToField(lData.Fields[2]);
    lParam.AssignToField(lData.Fields[3]);
    AssertEquals('GUID field',cGuidText,lData.Fields[0].AsString);
    AssertEquals('string field',cGuidText,lData.Fields[1].AsString);
    AssertEquals('bytes field',cGuidText,GUIDToString(lData.Fields[2].AsGuid));
    AssertEquals('memo field',cGuidText,lData.Fields[3].AsString);
    lOther.Clear;
    lOther.AssignFromField(lData.Fields[0]);
    AssertTrue('data type from a field',lOther.DataType=ftGuid);
    AssertEquals('value from a field',cGuidText,lOther.AsString);
    lData.Fields[0].Clear;
    lOther.AssignFromField(lData.Fields[0]);
    AssertTrue('null from a field',lOther.IsNull);
    lOther.AssignToField(lData.Fields[1]);
    AssertTrue('null to a field',lData.Fields[1].IsNull);
  finally
    lData.Free;
    lParams.Free;
  end;
end;

procedure TTestLocalDatasets.TestFieldAsBCD;
var
  lData: TBufDataset;
  i: Integer;
  lWhat, lText: string;
begin
  lData:=NewTypedDataset(
    [ftShortInt, ftByte, ftSmallint, ftWord, ftInteger, ftLongWord, ftLargeint, ftString, ftWideString, ftBoolean, ftDateTime],
    [0,          0,      0,          0,      0,         0,          0,          30,       30,           0,         0]);
  try
    for i:=0 to 8 do
      begin
      lWhat:=lData.Fields[i].ClassName+', ';
      AssertEquals(lWhat+'null reads as 0','0',BCDToStr(lData.Fields[i].AsBCD));
      lData.Fields[i].AsBCD:=StrToBCD('100');
      AssertEquals(lWhat+'value','100',lData.Fields[i].AsString);
      AssertEquals(lWhat+'read back','100',BCDToStr(lData.Fields[i].AsBCD));
      lText:='12'+DefaultFormatSettings.DecimalSeparator+'25';
      lData.Fields[i].AsBCD:=StrToBCD(lText);
      if i<7 then
        lText:='12';
      AssertEquals(lWhat+'a value with places',lText,lData.Fields[i].AsString);
      AssertEquals(lWhat+'a value with places read back',lText,BCDToStr(lData.Fields[i].AsBCD));
      end;
    lData.Fields[6].AsLargeInt:=High(Int64);
    AssertEquals('the highest integer','9223372036854775807',BCDToStr(lData.Fields[6].AsBCD));
    lData.Fields[6].AsLargeInt:=Low(Int64);
    AssertEquals('the lowest integer','-9223372036854775808',BCDToStr(lData.Fields[6].AsBCD));
    lData.Fields[7].AsBCD:=StrToBCD('12345678901234567890123456789');
    AssertEquals('text of many digits','12345678901234567890123456789',lData.Fields[7].AsString);
    AssertEquals('text of many digits read back','12345678901234567890123456789',BCDToStr(lData.Fields[7].AsBCD));
    try
      lData.Fields[6].AsBCD:=StrToBCD('12345678901234567890123456789');
      Fail('a value that no currency holds');
    except
      on E: EDatabaseError do;
    end;
    // a boolean and a date have a text that is no number
    lData.Fields[9].AsBoolean:=True;
    lData.Fields[10].AsDateTime:=EncodeDate(2026,1,2);
    for i:=9 to 10 do
      try
        lData.Fields[i].AsBCD;
        Fail(lData.Fields[i].ClassName+' read');
      except
        on E: eBCDException do;
      end;
  finally
    lData.Free;
  end;
end;

procedure TTestLocalDatasets.TestFieldAsLargeUInt;
var
  lData: TBufDataset;
  i: Integer;
  lWhat: string;
begin
  lData:=NewTypedDataset([ftLargeint,ftLongWord,ftInteger,ftFloat,ftString,ftWideString],[0,0,0,0,30,30]);
  try
    for i:=0 to 5 do
      begin
      lWhat:=lData.Fields[i].ClassName+', ';
      if i<4 then
        AssertTrue(lWhat+'null reads as 0',lData.Fields[i].AsLargeUInt=0);
      lData.Fields[i].AsLargeUInt:=100;
      AssertEquals(lWhat+'value','100',lData.Fields[i].AsString);
      AssertTrue(lWhat+'read back',lData.Fields[i].AsLargeUInt=100);
      end;
    lData.Fields[0].AsLargeUInt:=High(QWord);
    AssertTrue('the highest value as LargeInt',lData.Fields[0].AsLargeInt=-1);
    AssertTrue('the highest value read back',lData.Fields[0].AsLargeUInt=High(QWord));
    for i:=4 to 5 do
      begin
      lData.Fields[i].AsLargeUInt:=High(QWord);
      AssertEquals('the highest value as text','18446744073709551615',lData.Fields[i].AsString);
      AssertTrue('the highest value read back from text',lData.Fields[i].AsLargeUInt=High(QWord));
      end;
  finally
    lData.Free;
  end;
end;

initialization
  RegisterTest(TTestLocalDatasets);
end.
