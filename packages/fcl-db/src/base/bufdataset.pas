{
    This file is part of the Free Pascal run time library.
    Copyright (c) 1999-2014 by Joost van der Sluis and other members of the
    Free Pascal development team

    BufDataset implementation

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

{$IFNDEF FPC_DOTTEDUNITS}
unit BufDataset;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}
{$h+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses System.Classes,System.SysUtils,Data.Db,Data.Bufdataset_parser;
{$ELSE FPC_DOTTEDUNITS}
uses Classes,Sysutils,db,bufdataset_parser;
{$ENDIF FPC_DOTTEDUNITS}

type
  TCustomBufDataset = Class;

  TResolverErrorEvent = procedure(Sender: TObject; DataSet: TCustomBufDataset; E: EUpdateError;
    UpdateKind: TUpdateKind; var Response: TResolverResponse) of object;

  { TBufFieldDef }

  TBufFieldDef = class(TFieldDef)
  published
    // Code page of ftString, ftFixedChar and ftMemo data
    property Codepage write SetCodePage default CP_ACP;
  end;

  { TBufFieldDefs }

  TBufFieldDefs = class(TFieldDefs)
  protected
    class function FieldDefClass : TFieldDefClass; override;
  end;

  { TBlobBuffer }

  PBlobBuffer = ^TBlobBuffer;
  TBlobBuffer = record
    FieldNo : integer;
    OrgBufID: integer;
    Buffer  : pointer;
    Size    : PtrInt;
  end;

  PBufBlobField = ^TBufBlobField;
  TBufBlobField = record
    ConnBlobBuffer : array[0..11] of byte; // DB specific data is stored here
    BlobBuffer     : PBlobBuffer;
  end;

  TApplyRecUpdateResult = Record
    HadError : Boolean;
    Response : TResolverResponse;
    Async : Boolean;
  end;

  { TBufBlobStream }

  TBufBlobStream = class(TStream)
  private
    FField      : TBlobField;
    FDataSet    : TCustomBufDataset;
    FBlobBuffer : PBlobBuffer;
    FPosition   : PtrInt;
    FModified   : boolean;
  protected
    function Seek(Offset: Longint; Origin: Word): Longint; override;
    function Read(var Buffer; Count: Longint): Longint; override;
    function Write(const Buffer; Count: Longint): Longint; override;
  public
    constructor Create(Field: TBlobField; Mode: TBlobStreamMode);
    destructor Destroy; override;
  end;


  PBufRecLinkItem = ^TBufRecLinkItem;
  TBufRecLinkItem = record
    prior   : PBufRecLinkItem;
    next    : PBufRecLinkItem;
  end;

  PBufBookmark = ^TBufBookmark;
  TBufBookmark = record
    BookmarkData : PBufRecLinkItem;
    BookmarkInt  : integer; // was used by TArrayBufIndex
    BookmarkFlag : TBookmarkFlag;
    // Record generation of the dataset when the bookmark was taken
    BookmarkGen  : integer;
  end;

  // Record of the filtered record list with its 1-based position in that list
  TBufRecPosition = record
    Rec   : PBufRecLinkItem;
    RecNo : integer;
  end;
  TBufRecPositions = array of TBufRecPosition;

  TRecUpdateBuffer = record
    Processing         : Boolean;
    UpdateKind         : TUpdateKind;
{  BookMarkData:
     - Is -1 if the update has canceled out. For example: an appended record has been deleted again
     - If UpdateKind is ukInsert, it contains a bookmark to the newly created record
     - If UpdateKind is ukModify, it contains a bookmark to the record with the new data
     - If UpdateKind is ukDelete, it contains a bookmark to the deleted record (ie: the record is still there)
}
    BookmarkData       : TBufBookmark;
{  NextBookMarkData:
     - If UpdateKind is ukDelete, it contains a bookmark to the record just after the deleted record
}
    NextBookmarkData   : TBufBookmark;
{  OldValuesBuffer:
     - If UpdateKind is ukModify, it contains a record buffer which contains the old data
     - If UpdateKind is ukDelete, it contains a record buffer with the data of the deleted record
}
    OldValuesBuffer    : TRecordBuffer;
  end;
  TRecordsUpdateBuffer = array of TRecUpdateBuffer;

  TCompareFunc = function(subValue, aValue: pointer; size: integer; options: TLocateOptions): int64;

  TDBCompareRec = record
                   CompareFunc : TCompareFunc;
                   Off         : PtrInt;
                   NullBOff    : PtrInt;
                   FieldInd    : longint;
                   Size        : integer;
                   Options     : TLocateOptions;
                   Desc        : Boolean;
                  end;
  TDBCompareStruct = array of TDBCompareRec;

  { TBufIndex }

  TBufIndex = class(TObject)
  private
    FDataset : TCustomBufDataset;
  protected
    function GetBookmarkSize: integer; virtual; abstract;
    function GetCurrentBuffer: Pointer; virtual; abstract;
    function GetCurrentRecord: TRecordBuffer; virtual; abstract;
    function GetIsInitialized: boolean; virtual; abstract;
    function GetSpareBuffer: TRecordBuffer; virtual; abstract;
    function GetSpareRecord: TRecordBuffer; virtual; abstract;
    function GetRecNo: Longint; virtual; abstract;
    procedure SetRecNo(ARecNo: Longint); virtual; abstract;
  public
    DBCompareStruct : TDBCompareStruct;
    Name            : String;
    FieldsName      : String;
    CaseinsFields   : String;
    DescFields      : String;
    Options         : TIndexOptions;
    IndNr           : integer;

    constructor Create(const ADataset : TCustomBufDataset); virtual;
    function ScrollBackward : TGetResult; virtual; abstract;
    function ScrollForward : TGetResult;  virtual; abstract;
    function GetCurrent : TGetResult;  virtual; abstract;
    function ScrollFirst : TGetResult;  virtual; abstract;
    procedure ScrollLast; virtual; abstract;
    // Gets prior/next record relative to given bookmark; does not change current record
    function GetRecord(ABookmark: PBufBookmark; GetMode: TGetMode): TGetResult; virtual;

    procedure SetToFirstRecord; virtual; abstract;
    procedure SetToLastRecord; virtual; abstract;

    procedure StoreCurrentRecord;  virtual; abstract;
    procedure RestoreCurrentRecord;  virtual; abstract;

    function CanScrollForward : Boolean;  virtual; abstract;
    procedure DoScrollForward;  virtual; abstract;

    procedure StoreCurrentRecIntoBookmark(const ABookmark: PBufBookmark);  virtual; abstract;
    procedure StoreSpareRecIntoBookmark(const ABookmark: PBufBookmark);  virtual; abstract;
    procedure GotoBookmark(const ABookmark : PBufBookmark); virtual; abstract;
    function BookmarkValid(const ABookmark: PBufBookmark): boolean; virtual;
    function CompareBookmarks(const ABookmark1, ABookmark2 : PBufBookmark) : integer; virtual;
    function SameBookmarks(const ABookmark1, ABookmark2 : PBufBookmark) : boolean; virtual;

    procedure InitialiseIndex; virtual; abstract;

    procedure InitialiseSpareRecord(const ASpareRecord : TRecordBuffer); virtual; abstract;
    procedure ReleaseSpareRecord; virtual; abstract;

    procedure BeginUpdate; virtual; abstract;
    // Adds a record to the end of the index as the new last record (spare record)
    // Normally only used in GetNextPacket
    procedure AddRecord; virtual; abstract;
    // Inserts a record before the current record, or if the record is sorted,
    // inserts it in the proper position
    procedure InsertRecordBeforeCurrentRecord(Const ARecord : TRecordBuffer); virtual; abstract;
    procedure RemoveRecordFromIndex(const ABookmark : TBufBookmark); virtual; abstract;
    procedure OrderCurrentRecord; virtual; abstract;
    procedure EndUpdate; virtual; abstract;

    property SpareRecord : TRecordBuffer read GetSpareRecord;
    property SpareBuffer : TRecordBuffer read GetSpareBuffer;
    property CurrentRecord : TRecordBuffer read GetCurrentRecord;
    property CurrentBuffer : Pointer read GetCurrentBuffer;
    property IsInitialized : boolean read GetIsInitialized;
    property BookmarkSize : integer read GetBookmarkSize;
    property RecNo : Longint read GetRecNo write SetRecNo;
  end;

  { TDoubleLinkedBufIndex }

  TDoubleLinkedBufIndex = class(TBufIndex)
  private
    FCursOnFirstRec : boolean;

    FStoredRecBuf  : PBufRecLinkItem;
    FCurrentRecBuf  : PBufRecLinkItem;
  protected
    function GetBookmarkSize: integer; override;
    function GetCurrentBuffer: Pointer; override;
    function GetCurrentRecord: TRecordBuffer; override;
    function GetIsInitialized: boolean; override;
    function GetSpareBuffer: TRecordBuffer; override;
    function GetSpareRecord: TRecordBuffer; override;
    function GetRecNo: Longint; override;
    procedure SetRecNo(ARecNo: Longint); override;
  public
    FLastRecBuf     : PBufRecLinkItem;
    FFirstRecBuf    : PBufRecLinkItem;
    FNeedScroll     : Boolean;

    function ScrollBackward : TGetResult; override;
    function ScrollForward : TGetResult; override;
    function GetCurrent : TGetResult; override;
    function ScrollFirst : TGetResult; override;
    procedure ScrollLast; override;
    function GetRecord(ABookmark: PBufBookmark; GetMode: TGetMode): TGetResult; override;

    procedure SetToFirstRecord; override;
    procedure SetToLastRecord; override;

    procedure StoreCurrentRecord; override;
    procedure RestoreCurrentRecord; override;

    function CanScrollForward : Boolean; override;
    procedure DoScrollForward; override;

    procedure StoreCurrentRecIntoBookmark(const ABookmark: PBufBookmark); override;
    procedure StoreSpareRecIntoBookmark(const ABookmark: PBufBookmark); override;
    procedure GotoBookmark(const ABookmark : PBufBookmark); override;
    function CompareBookmarks(const ABookmark1, ABookmark2: PBufBookmark): integer; override;
    function SameBookmarks(const ABookmark1, ABookmark2 : PBufBookmark) : boolean; override;
    procedure InitialiseIndex; override;

    procedure InitialiseSpareRecord(const ASpareRecord : TRecordBuffer); override;
    procedure ReleaseSpareRecord; override;

    procedure BeginUpdate; override;
    procedure AddRecord; override;
    procedure InsertRecordBeforeCurrentRecord(Const ARecord : TRecordBuffer); override;
    procedure RemoveRecordFromIndex(const ABookmark : TBufBookmark); override;
    procedure OrderCurrentRecord; override;
    procedure EndUpdate; override;
  end;

  { TUniDirectionalBufIndex }

  TUniDirectionalBufIndex = class(TBufIndex)
  private
    FSPareBuffer:  TRecordBuffer;
  protected
    function GetBookmarkSize: integer; override;
    function GetCurrentBuffer: Pointer; override;
    function GetCurrentRecord: TRecordBuffer; override;
    function GetIsInitialized: boolean; override;
    function GetSpareBuffer: TRecordBuffer; override;
    function GetSpareRecord: TRecordBuffer; override;
    function GetRecNo: Longint; override;
    procedure SetRecNo(ARecNo: Longint); override;
  public
    function ScrollBackward : TGetResult; override;
    function ScrollForward : TGetResult; override;
    function GetCurrent : TGetResult; override;
    function ScrollFirst : TGetResult; override;
    procedure ScrollLast; override;

    procedure SetToFirstRecord; override;
    procedure SetToLastRecord; override;

    procedure StoreCurrentRecord; override;
    procedure RestoreCurrentRecord; override;

    function CanScrollForward : Boolean; override;
    procedure DoScrollForward; override;

    procedure StoreCurrentRecIntoBookmark(const ABookmark: PBufBookmark); override;
    procedure StoreSpareRecIntoBookmark(const ABookmark: PBufBookmark); override;
    procedure GotoBookmark(const ABookmark : PBufBookmark); override;

    procedure InitialiseIndex; override;
    procedure InitialiseSpareRecord(const ASpareRecord : TRecordBuffer); override;
    procedure ReleaseSpareRecord; override;

    procedure BeginUpdate; override;
    procedure AddRecord; override;
    procedure InsertRecordBeforeCurrentRecord(Const ARecord : TRecordBuffer); override;
    procedure RemoveRecordFromIndex(const ABookmark : TBufBookmark); override;
    procedure OrderCurrentRecord; override;
    procedure EndUpdate; override;
  end;


  { TArrayBufIndex }

  TArrayBufIndex = class(TBufIndex)
  private
    FStoredRecBuf  : integer;

    FInitialBuffers,
    FGrowBuffer     : integer;
    Function GetRecordFromBookmark(ABookmark: TBufBookmark) : integer;
  protected
    function GetBookmarkSize: integer; override;
    function GetCurrentBuffer: Pointer; override;
    function GetCurrentRecord: TRecordBuffer; override;
    function GetIsInitialized: boolean; override;
    function GetSpareBuffer: TRecordBuffer; override;
    function GetSpareRecord: TRecordBuffer; override;
    function GetRecNo: Longint; override;
    procedure SetRecNo(ARecNo: Longint); override;
  public
    FRecordArray    : array of Pointer;
    FCurrentRecInd  : integer;
    FLastRecInd     : integer;
    FNeedScroll     : Boolean;
    constructor Create(const ADataset: TCustomBufDataset); override;
    function ScrollBackward : TGetResult; override;
    function ScrollForward : TGetResult; override;
    function GetCurrent : TGetResult; override;
    function ScrollFirst : TGetResult; override;
    procedure ScrollLast; override;

    procedure SetToFirstRecord; override;
    procedure SetToLastRecord; override;

    procedure StoreCurrentRecord; override;
    procedure RestoreCurrentRecord; override;

    function CanScrollForward : Boolean; override;
    procedure DoScrollForward; override;

    procedure StoreCurrentRecIntoBookmark(const ABookmark: PBufBookmark); override;
    procedure StoreSpareRecIntoBookmark(const ABookmark: PBufBookmark); override;
    procedure GotoBookmark(const ABookmark : PBufBookmark); override;

    procedure InitialiseIndex; override;

    procedure InitialiseSpareRecord(const ASpareRecord : TRecordBuffer); override;
    procedure ReleaseSpareRecord; override;

    procedure BeginUpdate; override;
    procedure AddRecord; override;
    procedure InsertRecordBeforeCurrentRecord(Const ARecord : TRecordBuffer); override;
    procedure RemoveRecordFromIndex(const ABookmark : TBufBookmark); override;
    procedure EndUpdate; override;
  end;


  { TBufDatasetReader }

type
  TRowStateValue = (rsvOriginal, rsvDeleted, rsvInserted, rsvUpdated, rsvDetailUpdates);
  TRowState = set of TRowStateValue;

type

  { TDataPacketReader }

  TDataPacketFormat = (dfBinary,dfXML,dfXMLUTF8,dfAny,dfDefault);

  TDataPacketHandlerClass = class of TDataPacketHandler;
  TDataPacketHandler = class(TObject)
    FDataSet: TCustomBufDataset;
    FStream : TStream;
  protected
    class function RowStateToByte(const ARowState : TRowState) : byte;
    class function ByteToRowState(const AByte : Byte) : TRowState;
    procedure RestoreBlobField(AField: TField; ASource: pointer; ASize: integer);
    // Set the code page of a field definition read from the stream
    class procedure SetFieldDefCodePage(aFieldDef: TFieldDef; aCodePage: TSystemCodePage);
    // An open, empty dataset with definitions aDefs, for the records of a dataset field
    function NestedRowsDataset(aDefs: TFieldDefs): TCustomBufDataset;
    // Loads the records of dataset field AField of the current record into aRows; False when there are none
    function LoadNestedRows(AField: TField; aRows: TCustomBufDataset): Boolean;
    // Stores the records of aRows as value of dataset field AField of the current record
    procedure StoreNestedRows(AField: TField; aRows: TCustomBufDataset);
    // The AutoInc value of aRows
    function GetRowsAutoInc(aRows: TCustomBufDataset): Longint;
    // Sets the AutoInc value of aRows
    procedure SetRowsAutoInc(aRows: TCustomBufDataset; aValue: Longint);
    // The AutoInc value of the records of dataset field aIndex (0-based) of the dataset
    function GetNestedAutoInc(aIndex: Integer): Longint;
    // Sets the AutoInc value of the records of dataset field aIndex (0-based) of the dataset
    procedure SetNestedAutoInc(aIndex: Integer; aValue: Longint);
    property DataSet: TCustomBufDataset read FDataSet;
    property Stream: TStream read FStream;
  public
    constructor Create(ADataSet: TCustomBufDataset; AStream : TStream); virtual;
    // Load a dataset from stream:
    // Load the field definitions from a stream.
    procedure LoadFieldDefs(var AnAutoIncValue : integer); virtual; abstract;
    // Is called before the records are loaded
    procedure InitLoadRecords; virtual; abstract;
    // Returns if there is at least one more record available in the stream
    function GetCurrentRecord : boolean; virtual; abstract;
    // Return the RowState of the current record, and the order of the update
    function GetRecordRowState(out AUpdOrder : Integer) : TRowState; virtual; abstract;
    // Store a record from stream in the current record buffer
    procedure RestoreRecord; virtual; abstract;
    // Move the stream to the next record
    procedure GotoNextRecord; virtual; abstract;

    // Store a dataset to stream:
    // Save the field definitions to a stream.
    procedure StoreFieldDefs(AnAutoIncValue : integer); virtual; abstract;
    // Save a record from the current record buffer to the stream
    procedure StoreRecord(ARowState : TRowState; AUpdOrder : integer = 0); virtual; abstract;
    // Is called after all records are stored
    procedure FinalizeStoreRecords; virtual; abstract;
    // Checks if the provided stream is of the right format for this class
    class function RecognizeStream(AStream : TStream) : boolean; virtual; abstract;
    // True when the handler stores array and object (ADT) fields
    class function SupportsObjectFields : boolean; virtual;
    // True when the handler stores dataset fields
    class function SupportsNestedData : boolean; virtual;
  end;
  TDataPacketReaderClass = TDataPacketHandlerClass;
  TDataPacketReader = TDataPacketHandler;

  { TFpcBinaryDatapacketReader }

  { Data layout:
     Header section:
       Identification: 13 bytes: 'BinBufDataSet'
       Version: 1 byte
     Columns section:
       Number of Fields: 2 bytes
       For each FieldDef: Name, DisplayName, Size: 2 bytes, DataType: 2 bytes, ReadOnlyAttr: 1 byte,
                          CodePage: 2 bytes (version 3.1)
     Parameter section:
       AutoInc Value: 4 bytes
     Rows section:
       Row header: each row begins with $fe: 1 byte
                   row state: 1 byte (original, deleted, inserted, modified)
                   update order: 4 bytes
                   null bitmap: 1 byte per each 8 fields (if field is null corresponding bit is 1)
       Row data: variable length data are prefixed with 4 byte length indicator
                 null fields are not stored (see: null bitmap)
                 ftString and ftFixedChar data are UTF-8 encoded (version 3.1)
  }

  TFpcBinaryDatapacketHandler = class(TDataPacketHandler)
  private
    const
      FpcBinaryIdent1 = 'BinBufDataset'; // Old version 1; support for transient period;
      FpcBinaryIdent2 = 'BinBufDataSet';
      AnsiStringFieldTypes = [ftString,ftFixedChar];
      UnicodeStringFieldTypes = [ftWideString,ftFixedWideChar];
      BlobFieldTypes = ftBlobTypes+[ftDataSet];
      VarLenFieldTypes = AnsiStringFieldTypes + UnicodeStringFieldTypes + BlobFieldTypes + [ftBytes,ftVarBytes];
    var
      FNullBitmapSize: integer;
      FNullBitmap: TBytes;
    function HasCodePages: Boolean;
    // True when a field definition has child definitions or is a variant
    function NeedsVersion32: Boolean;
    function ReadUTF8String: UTF8String;
    procedure WriteUTF8String(const aValue: UTF8String);
    // Reads field definitions with their child definitions (version 3.2)
    procedure ReadDefs(aDefs: TFieldDefs);
    // Writes field definitions with their child definitions (version 3.2)
    procedure WriteDefs(aDefs: TFieldDefs);
    // Reads a variant written by WriteVariant
    function ReadVariant: Variant;
    // Writes the type and value of a variant (version 3.2)
    procedure WriteVariant(const aValue: Variant);
    // Writes the values of the current record buffer, one per field definition
    procedure StoreRawRecord;
    // Reads values written by StoreRawRecord into the current record buffer
    procedure RestoreRawRecord;
  protected
    var
      FVersion: byte;
      FRawRows: boolean;
  public
    constructor Create(ADataSet: TCustomBufDataset; AStream : TStream); override;
    procedure LoadFieldDefs(var AnAutoIncValue : integer); override;
    procedure StoreFieldDefs(AnAutoIncValue : integer); override;
    // Starts reading or writing records without header: the AutoInc value, then the records
    procedure BeginRows(var aAutoInc: Longint; aWrite: Boolean);
    procedure InitLoadRecords; override;
    function GetCurrentRecord : boolean; override;
    function GetRecordRowState(out AUpdOrder : Integer) : TRowState; override;
    procedure RestoreRecord; override;
    procedure GotoNextRecord; override;
    procedure StoreRecord(ARowState : TRowState; AUpdOrder : integer = 0); override;
    procedure FinalizeStoreRecords; override;
    class function RecognizeStream(AStream : TStream) : boolean; override;
    class function SupportsObjectFields : boolean; override;
    class function SupportsNestedData : boolean; override;
  end;
  TFpcBinaryDatapacketReader = TFpcBinaryDatapacketHandler;

  { TCustomBufDataset }

  TCustomBufDataset = class(TDBDataSet)
  Private
    Type

      { TBufDatasetIndex }
      TIndexType = (itNormal,itDefault,itCustom);
      TBufDatasetIndex = Class(TIndexDef)
      private
        FBufferIndex: TBufIndex;
        FDiscardOnClose: Boolean;
        FIndexType : TIndexType;
      Public
        Destructor Destroy; override;
        // Free FBufferIndex;
        Procedure Clearindex;
        // Set TIndexDef properties on FBufferIndex;
        Procedure SetIndexProperties;
        // Return true if the buffer must be built.
        // Default buffer must not be built, custom only when it is not the current.
        Function MustBuild(aCurrent : TBufDatasetIndex) : Boolean;
        // Return true if the buffer must be updated
        // This are all indexes except custom, unless it is the active index
        Function IsActiveIndex(aCurrent : TBufDatasetIndex) : Boolean;
        // The actual buffer.
        Property BufferIndex : TBufIndex Read FBufferIndex Write FBufferIndex;
        // If the Index is created after Open, then it will be discarded on close.
        Property DiscardOnClose : Boolean Read FDiscardOnClose;
        // Skip build of this index
        Property IndexType : TIndexType Read FIndexType Write FIndexType;
      end;

      { TBufDatasetIndexDefs }
      TBufDatasetIndexDefs = Class(TIndexDefs)
      private
        function GetBufDatasetIndex(AIndex : Integer): TBufDatasetIndex;
        function GetBufferIndex(AIndex : Integer): TBufIndex;
      Public
        Constructor Create(aDataset : TDataset); override;
        // Does not raise an exception if not found.
        function FindIndex(const IndexName: string): TBufDatasetIndex;
        Property BufIndexdefs [AIndex : Integer] : TBufDatasetIndex Read GetBufDatasetIndex;
        Property BufIndexes [AIndex : Integer] : TBufIndex Read GetBufferIndex;
      end;

    procedure BuildCustomIndex;
    function GetBufIndex(Aindex : Integer): TBufIndex;
    function GetBufIndexDef(Aindex : Integer): TBufDatasetIndex;
    function GetCurrentIndexBuf: TBufIndex;
    procedure InitUserIndexes;
  private
    FFileName: TFileName;
    FReadFromFile   : boolean;
    FFileStream     : TFileStream;
    FPacketHandler  : TDataPacketReader;
    FMaxIndexesCount: integer;
    FDefaultIndex,
    FCurrentIndexDef : TBufDatasetIndex;
    FFilterBuffer   : TRecordBuffer;
    FBRecordCount   : integer;
    FFilteredRecs   : array of PBufRecLinkItem;
    FFilteredCount  : integer;
    FFilteredValid  : boolean;
    FFilteredStale  : boolean;
    FFilteredScanning : boolean;
    FFilteredIndex  : TBufIndex;
    FFilteredLastRec : PBufRecLinkItem;
    FFilteredPositions : TBufRecPositions;
    FFilteredPositionCount : integer;
    FReadOnly       : Boolean;
    FSavedState     : TDatasetState;
    FPacketRecords  : integer;
    FRecordSize     : Integer;
    FIndexFieldNames : String;
    FIndexName      : String;
    FNullmaskSize   : byte;
    FOpen           : Boolean;
    FUpdateBuffer   : TRecordsUpdateBuffer;
    FCurrentUpdateBuffer : integer;
    FAutoIncValue   : longint;
    FAutoIncField   : TField;
    FIndexes        : TBufDataSetIndexDefs;
    FParser         : TBufDatasetParser;
    FFieldBufPositions : array of longint;
    FChildPositions : array of longint;
    FAllPacketsFetched : boolean;
    FOnUpdateError  : TResolverErrorEvent;

    FBlobBuffers      : array of PBlobBuffer;
    FUpdateBlobBuffers: array of PBlobBuffer;
    FManualMergeChangeLog : Boolean;
    FRefreshing : Boolean;
    FNestedAutoIncValues : array of longint;
    FVariantBuffers : array of PVariant;
    FRecordGeneration : integer;

    // Frees the variant values referenced by the record buffers.
    procedure FreeVariantBuffers;
    // A new variant value owned by the dataset, for a record buffer.
    function NewVariantBuffer(const aValue: Variant): PVariant;

    // Address of the blob value of top-level field aFieldNo (0-based) in aBuffer.
    function BlobSlot(aBuffer: TRecordBuffer; aFieldNo: Integer): PBufBlobField;
    // Sets the blob value of top-level field aFieldNo in aBuffer; nil makes it null.
    procedure StoreBlobSlot(aBuffer: TRecordBuffer; aFieldNo: Integer; aBlob: PBlobBuffer);
    // Frees aOld when it is a committed update blob buffer that aKeep does not reference.
    procedure ReleaseSupersededBlob(aOld: PBlobBuffer; aKeep: TRecordBuffer; aFieldNo: Integer);
    // Calls ReleaseSupersededBlob for each blob value of aCurrent.
    procedure ReleaseSupersededBlobs(aCurrent, aKeep: TRecordBuffer);
    // The bytes of the blob value of aField in the current buffer.
    function GetBlobSlotBytes(aField: TField): TBytes;
    // Frees all records, update buffers and blob buffers; the indexes stay, empty.
    procedure ClearRecordData;
    // Loads the records of the nested dataset from the current record of the parent.
    procedure LoadNestedRecords;
    // Reloads the records of the nested dataset after the parent changed record.
    procedure ReloadNested;
    // Writes the records of the nested dataset into the current record of the parent.
    procedure StoreNestedRecords;
    // Writes the AutoInc value and the current records in the order of the default index.
    procedure WriteNestedRows(aStream: TStream);
    // Reads the nested records stored in aField of the active record; False when there are none.
    function GetNestedData(aField: TField; aStream: TStream; out aAutoInc: Longint): Boolean;
    // Stores the nested records in aData (nil or empty: none) in aField of the current record.
    procedure SetNestedData(aField: TField; aData: TStream; aAutoInc: Longint);

    procedure ProcessFieldsToCompareStruct(const AFields, ADescFields, ACInsFields: TList;
      const AIndexOptions: TIndexOptions; const ALocateOptions: TLocateOptions; out ACompareStruct: TDBCompareStruct);
    function BufferOffset: integer;
    function GetFieldSize(FieldDef : TFieldDef) : longint;
    // Size of the composite value of an array or object definition: a null byte and the value of each element or member.
    function GetObjectFieldSize(FieldDef : TFieldDef) : longint;
    // Fills FChildPositions for the definitions in aDefs (in FieldDefList order) whose values start at aBase.
    procedure CalcChildPositions(aDefs: TFieldDefs; aBase: Longint; aTop: Boolean; var aIndex: Integer);
    procedure CalcRecordSize;
    function  IntAllocRecordBuffer: TRecordBuffer;
    function  GetCurrentBuffer: TRecordBuffer;
    procedure CurrentRecordToBuffer(Buffer: TRecordBuffer);
    function LoadBuffer(Buffer : TRecordBuffer): TGetResult;
    procedure FetchAll;
    function GetRecordUpdateBuffer(const ABookmark : TBufBookmark; IncludePrior : boolean = false; AFindNext : boolean = false) : boolean;
    function GetRecordUpdateBufferCached(const ABookmark : TBufBookmark; IncludePrior : boolean = false) : boolean;
    function GetActiveRecordUpdateBuffer : boolean;
    procedure CancelRecordUpdateBuffer(AUpdateBufferIndex: integer; var ABookmark: TBufBookmark);
    procedure ParseFilter(const AFilter: string);
    // True when Filter or OnFilterRecord restricts the records and the filtered record list applies.
    function FilterRestricts: Boolean;
    // Marks the filtered record list as out of date.
    procedure InvalidateFilteredRecs;
    // Brings the filtered record list up to date with the fetched records of the current index.
    procedure UpdateFilteredRecs;
    // Adds the accepted records after aFromRec (nil: from the first record) to the filtered record list.
    procedure ScanFilteredRecs(aFromRec: PBufRecLinkItem);
    // 1-based position of aRec in the filtered record list, 0 when it is not in the list.
    function FilteredRecNo(aRec: PBufRecLinkItem): Integer;
    // Packet handling
    procedure IntLoadFieldDefsFromPacket(aReader : TDataPacketHandler); virtual;
    procedure IntLoadRecordsFromPacket(aReader : TDataPacketHandler);  virtual;
    function GetBufUniDirectional: boolean;
    // indexes handling
    function GetIndexDefs : TIndexDefs;
    function GetIndexFieldNames: String;
    function GetIndexName: String;
    procedure SetIndexFieldNames(const AValue: String);
    procedure SetIndexName(const AValue: String);
    procedure SetMaxIndexesCount(const AValue: Integer);
    procedure SetBufUniDirectional(const AValue: boolean);
    Function DefaultIndex : TBufDatasetIndex;
    Function DefaultBufferIndex : TBufIndex;
    procedure InitDefaultIndexes;
    procedure BuildIndex(AIndex : TBufIndex);
    procedure BuildIndexes;
    procedure RemoveRecordFromIndexes(const ABookmark : TBufBookmark);
    procedure InternalCreateIndex(F: TBufDataSetIndex); virtual;
    // Create and build the buffer of an index definition added to IndexDefs while the dataset is open
    procedure CreateIndexWhileActive(F: TBufDataSetIndex);
    // Position record for update. Note that no check on state is done.
    procedure PrepareForUpdate(aUpdate: TRecUpdateBuffer);
    // Apply update for current record. Called in sequence by ApplyUpdates. The active buffer is positioned on the record to be updated.
    function DoApplyUpdate(var aUpdate : TRecUpdateBuffer; AbortOnError : Boolean): TApplyRecUpdateResult;
    // Call this when an update failed. This will return true if update must be retried.
    function HandleUpdateError(aUpdate: TRecUpdateBuffer; var aResult: TApplyRecUpdateResult; E: Exception): Boolean;
    // Call this when a record has been resolved. It will free temp buffers.
    procedure ResolvedRecord(var aUpdate: TRecUpdateBuffer);
    Property CurrentIndexBuf : TBufIndex Read GetCurrentIndexBuf;
    Property CurrentIndexDef : TBufDatasetIndex Read FCurrentIndexDef;
    Property BufIndexDefs[Aindex : Integer] : TBufDatasetIndex Read GetBufIndexDef;
    Property BufIndexes[Aindex : Integer] : TBufIndex Read GetBufIndex;
  protected
    // abstract & virtual methods of TDataset
    class function DefaultReadFileFormat : TDataPacketFormat; virtual;
    class function DefaultWriteFileFormat : TDataPacketFormat; virtual;
    class function DefaultPacketClass : TDataPacketReaderClass ; virtual;
    function CreateDefaultPacketReader(aStream : TStream): TDataPacketReader ; virtual;
    procedure SetPacketRecords(aValue : integer); virtual;
    procedure SetRecNo(Value: Longint); override;
    function  GetRecNo: Longint; override;
    function GetChangeCount: integer; virtual;
    function  AllocRecordBuffer: TRecordBuffer; override;
    procedure FreeRecordBuffer(var Buffer: TRecordBuffer); override;
    procedure ClearCalcFields(Buffer: TRecordBuffer); override;
    procedure InternalInitRecord(Buffer: TRecordBuffer); override;
    function  GetCanModify: Boolean; override;
    function GetRecord(Buffer: TRecordBuffer; GetMode: TGetMode; DoCheck: Boolean): TGetResult; override;
    procedure DoBeforeClose; override;
    class function FieldDefsClass : TFieldDefsClass; override;
    procedure InternalInitFieldDefs; override;
    procedure InternalOpen; override;
    procedure InternalClose; override;
    function GetRecordSize: Word; override;
    procedure InternalPost; override;
    procedure InternalCancel; Override;
    procedure InternalDelete; override;
    procedure InternalFirst; override;
    procedure InternalLast; override;
    procedure InternalSetToRecord(Buffer: TRecordBuffer); override;
    procedure InternalGotoBookmark(ABookmark: Pointer); override;
    procedure SetBookmarkData(Buffer: TRecordBuffer; Data: Pointer); override;
    procedure SetBookmarkFlag(Buffer: TRecordBuffer; Value: TBookmarkFlag); override;
    procedure GetBookmarkData(Buffer: TRecordBuffer; Data: Pointer); override;
    function GetBookmarkFlag(Buffer: TRecordBuffer): TBookmarkFlag; override;
    function IsCursorOpen: Boolean; override;
    function  GetRecordCount: Longint; override;
    procedure ApplyRecUpdate(UpdateKind : TUpdateKind); virtual; deprecated;
    Function  ApplyRecUpdateEx(UpdateKind : TUpdateKind) : TApplyRecUpdateResult; virtual;
    procedure SetOnUpdateError(const AValue: TResolverErrorEvent);
    procedure SetFilterText(const Value: String); override; {virtual;}
    procedure SetFiltered(Value: Boolean); override; {virtual;}
    procedure SetFilterOptions(Value: TFilterOptions); override;
    procedure SetOnFilterRecord(const Value: TFilterRecordEvent); override;
    procedure InternalRefresh; override;
    procedure DataEvent(Event: TDataEvent; Info: PtrInt); override;
    // virtual or methods, which can be used by descendants
    function GetNewBlobBuffer : PBlobBuffer;
    function GetNewWriteBlobBuffer : PBlobBuffer;
    procedure FreeBlobBuffer(var ABlobBuffer: PBlobBuffer);
    Function InternalAddIndex(const AName, AFields : string; AOptions : TIndexOptions; const ADescFields: string;
      const ACaseInsFields: string) : TBufDatasetIndex; virtual;
    procedure BeforeRefreshOpenCursor; virtual;
    procedure DoFilterRecord(out Acceptable: Boolean); virtual;
    procedure SetReadOnly(AValue: Boolean); virtual;
    function IsReadFromPacket : Boolean;
    // Flags or adds a field definition for each fkInternalCalc field; True when a definition was added.
    function AddInternalCalcFieldDefs : Boolean;
    function getnextpacket : integer;
    function GetPacketReader(const Format: TDataPacketFormat; const AStream: TStream): TDataPacketReader; virtual;
    // abstracts, must be overridden by descendents
    function Fetch : boolean; virtual;
    function LoadField(FieldDef : TFieldDef;buffer : pointer; out CreateBlob : boolean) : boolean; virtual;
    procedure LoadBlobIntoBuffer(FieldDef: TFieldDef;ABlobBuf: PBufBlobField); virtual; abstract;
    function DoLocate(const KeyFields: string; const KeyValues: Variant; Options: TLocateOptions; DoEvents : Boolean) : boolean;
    Property Refreshing : Boolean Read FRefreshing;
  public
    constructor Create(AOwner: TComponent); override;
    function GetFieldData(Field: TField; Buffer: Pointer;
      NativeFormat: Boolean): Boolean; override;
    function GetFieldData(Field: TField; Buffer: Pointer): Boolean; override;
    procedure SetFieldData(Field: TField; Buffer: Pointer;
      NativeFormat: Boolean); override;
    procedure SetFieldData(Field: TField; Buffer: Pointer); override;
    procedure ApplyUpdates; virtual; overload;
    procedure ApplyUpdates(MaxErrors: Integer); virtual; overload;
    procedure MergeChangeLog;
    procedure RevertRecord;
    procedure CancelUpdates; virtual;
    destructor Destroy; override;
    function Locate(const KeyFields: string; const KeyValues: Variant; Options: TLocateOptions) : boolean; override;
    function Lookup(const KeyFields: string; const KeyValues: Variant; const ResultFields: string): Variant; override;
    function UpdateStatus: TUpdateStatus; override;
    function CreateBlobStream(Field: TField; Mode: TBlobStreamMode): TStream; override;
    procedure AddIndex(const AName, AFields : string; AOptions : TIndexOptions; const ADescFields: string = '';
      const ACaseInsFields: string = ''); virtual;
    procedure ClearIndexes;
    // Address of the value of element aIndex of array definition aDef in aBuffer, the record value of aDef.
    function ArrayElementBuffer(aDef: TFieldDef; aBuffer: Pointer; aIndex: Integer): Pointer;
    // Marks element aIndex of array definition aDef in the record value aBuffer as null or not null.
    procedure SetArrayElementNull(aDef: TFieldDef; aBuffer: Pointer; aIndex: Integer; aIsNull: Boolean);
    // True when element aIndex of array definition aDef in the record value aBuffer is null.
    function GetArrayElementNull(aDef: TFieldDef; aBuffer: Pointer; aIndex: Integer): Boolean;

    procedure SetDatasetPacket(AReader : TDataPacketHandler);
    procedure GetDatasetPacket(AWriter : TDataPacketHandler);
    procedure LoadFromStream(AStream : TStream; Format: TDataPacketFormat = dfDefault);
    procedure SaveToStream(AStream : TStream; Format: TDataPacketFormat = dfBinary);
    procedure LoadFromFile(const AFileName: string = ''; Format: TDataPacketFormat = dfDefault);
    procedure SaveToFile(const AFileName: string = ''; Format: TDataPacketFormat = dfBinary);
    procedure CreateDataset;
    Procedure Clear; // Will close and remove all field definitions.
    function BookmarkValid(ABookmark: TBookmark): Boolean; override;
    function CompareBookmarks(Bookmark1, Bookmark2: TBookmark): Longint; override;
    Procedure CopyFromDataset(DataSet : TDataSet;CopyData : Boolean=True);
    property ChangeCount : Integer read GetChangeCount;
    property MaxIndexesCount : Integer read FMaxIndexesCount write SetMaxIndexesCount default 2;
    property ReadOnly : Boolean read FReadOnly write SetReadOnly default false;
    property ManualMergeChangeLog : Boolean read FManualMergeChangeLog write FManualMergeChangeLog default False;
  published
    property FileName : TFileName read FFileName write FFileName;
    property PacketRecords : Integer read FPacketRecords write SetPacketRecords default 10;
    property OnUpdateError: TResolverErrorEvent read FOnUpdateError write SetOnUpdateError;
    property IndexDefs : TIndexDefs read GetIndexDefs;
    property IndexName : String read GetIndexName write SetIndexName;
    property IndexFieldNames : String read GetIndexFieldNames write SetIndexFieldNames;
    property UniDirectional: boolean read GetBufUniDirectional write SetBufUniDirectional default False;
  end;

  TBufDataset = class(TCustomBufDataset)
  private
    FCancelChangesOnRefresh: Boolean;
  protected
    procedure InternalRefresh; override;
  published
    property MaxIndexesCount;
    // TDataset stuff
    property FieldDefs;
    // True: object fields have child fields; False: array elements and object members are top-level fields
    property ObjectView default True;
    Property Active;
    Property AutoCalcFields;
    Property Filter;
    Property Filtered;
    Property ReadOnly;
    Property AfterCancel;
    Property AfterClose;
    Property AfterDelete;
    Property AfterEdit;
    Property AfterInsert;
    Property AfterOpen;
    Property AfterPost;
    Property AfterScroll;
    Property BeforeCancel;
    Property BeforeClose;
    Property BeforeDelete;
    Property BeforeEdit;
    Property BeforeInsert;
    Property BeforeOpen;
    Property BeforePost;
    Property BeforeScroll;
    Property OnCalcFields;
    Property OnDeleteError;
    Property OnEditError;
    Property OnFilterRecord;
    Property OnNewRecord;
    Property OnPostError;
    Property CancelChangesOnRefresh : Boolean Read FCancelChangesOnRefresh Write FCancelChangesOnRefresh default False;
  end;


procedure RegisterDatapacketReader(ADatapacketReaderClass : TDatapacketReaderClass; AFormat : TDataPacketFormat);

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses System.Variants, Data.Consts, Data.FMTBcd, Data.SqlTimSt, System.StrUtils;
{$ELSE FPC_DOTTEDUNITS}
uses variants, dbconst, FmtBCD, SqlTimSt, strutils;
{$ENDIF FPC_DOTTEDUNITS}

Const
  SDefaultIndex = 'DEFAULT_ORDER';
  SCustomIndex = 'CUSTOM_ORDER';
  Desc=' DESC';     //leading space is important
  LenDesc : integer = Length(Desc);
  Limiter=';';

Type
  TDatapacketReaderRegistration = record
    ReaderClass : TDatapacketReaderClass;
    Format      : TDataPacketFormat;
  end;

  // Access to the protected code page setter of any field definition
  TFieldDefCodePageAccess = class(TFieldDef);

var
  RegisteredDatapacketReaders : Array of TDatapacketReaderRegistration;

procedure RegisterDatapacketReader(ADatapacketReaderClass : TDatapacketReaderClass; AFormat : TDataPacketFormat);

begin
  setlength(RegisteredDatapacketReaders,length(RegisteredDatapacketReaders)+1);
  with RegisteredDatapacketReaders[length(RegisteredDatapacketReaders)-1] do
    begin
    Readerclass := ADatapacketReaderClass;
    Format      := AFormat;
    end;
end;

function GetRegisterDatapacketReader(AStream : TStream; AFormat : TDataPacketFormat; out ADataReaderClass : TDatapacketReaderRegistration) : boolean;

var
  i : integer;

begin
  Result := False;
  for i := 0 to length(RegisteredDatapacketReaders)-1 do
    if ((AFormat=dfAny) or (AFormat=RegisteredDatapacketReaders[i].Format)) then
      begin
      if (AStream=nil) or (RegisteredDatapacketReaders[i].ReaderClass.RecognizeStream(AStream)) then
        begin
        ADataReaderClass := RegisteredDatapacketReaders[i];
        Result := True;
        if (AStream <> nil) then AStream.Seek(0,soFromBeginning);
        break;
        end;
      AStream.Seek(0,soFromBeginning);
      end;
end;

function DBCompareText(subValue, aValue: pointer; size: integer; options: TLocateOptions): LargeInt;

begin
  if [loCaseInsensitive,loPartialKey]=options then
    Result := AnsiStrLIComp(PAnsiChar(subValue),PAnsiChar(aValue),length(PAnsiChar(subValue)))
  else if [loPartialKey] = options then
    Result := AnsiStrLComp(PAnsiChar(subValue),PAnsiChar(aValue),length(PAnsiChar(subValue)))
  else if [loCaseInsensitive] = options then
    Result := AnsiCompareText(PAnsiChar(subValue),PAnsiChar(aValue))
  else
    Result := AnsiCompareStr(PAnsiChar(subValue),PAnsiChar(aValue));
end;

function DBCompareWideText(subValue, aValue: pointer; size: integer; options: TLocateOptions): LargeInt;

begin
  if [loCaseInsensitive,loPartialKey]=options then
    Result := WideCompareText(pwidechar(subValue),LeftStr(pwidechar(aValue), Length(pwidechar(subValue))))
  else if [loPartialKey] = options then
      Result := WideCompareStr(pwidechar(subValue),LeftStr(pwidechar(aValue), Length(pwidechar(subValue))))
    else if [loCaseInsensitive] = options then
         Result := WideCompareText(pwidechar(subValue),pwidechar(aValue))
       else
         Result := WideCompareStr(pwidechar(subValue),pwidechar(aValue));
end;

function DBCompareByte(subValue, aValue: pointer; size: integer; options: TLocateOptions): LargeInt;

begin
  Result := PByte(subValue)^-PByte(aValue)^;
end;

function DBCompareSmallInt(subValue, aValue: pointer; size: integer; options: TLocateOptions): LargeInt;

begin
  Result := PSmallInt(subValue)^-PSmallInt(aValue)^;
end;

function DBCompareInt(subValue, aValue: pointer; size: integer; options: TLocateOptions): LargeInt;

begin
  Result := PInteger(subValue)^-PInteger(aValue)^;
end;

function DBCompareLargeInt(subValue, aValue: pointer; size: integer; options: TLocateOptions): LargeInt;

begin
  // A simple subtraction doesn't work, since it could be that the result
  // doesn't fit into a LargeInt
  if PLargeInt(subValue)^ < PLargeInt(aValue)^ then
    result := -1
  else if PLargeInt(subValue)^  > PLargeInt(aValue)^ then
    result := 1
  else
    result := 0;
end;

function DBCompareWord(subValue, aValue: pointer; size: integer; options: TLocateOptions): LargeInt;

begin
  Result := PWord(subValue)^-PWord(aValue)^;
end;

function DBCompareQWord(subValue, aValue: pointer; size: integer; options: TLocateOptions): LargeInt;

begin
  // A simple subtraction doesn't work, since it could be that the result
  // doesn't fit into a LargeInt
  if PQWord(subValue)^ < PQWord(aValue)^ then
    result := -1
  else if PQWord(subValue)^  > PQWord(aValue)^ then
    result := 1
  else
    result := 0;
end;

function DBCompareDouble(subValue, aValue: pointer; size: integer; options: TLocateOptions): LargeInt;
begin
  // A simple subtraction doesn't work, since it could be that the result
  // doesn't fit into a LargeInt
  if PDouble(subValue)^ < PDouble(aValue)^ then
    result := -1
  else if PDouble(subValue)^  > PDouble(aValue)^ then
    result := 1
  else
    result := 0;
end;

function DBCompareBCD(subValue, aValue: pointer; size: integer; options: TLocateOptions): LargeInt;
begin
  result:=BCDCompare(PBCD(subValue)^, PBCD(aValue)^);
end;

function DBCompareSQLTimeStamp(subValue, aValue: pointer; size: integer; options: TLocateOptions): LargeInt;
begin
  result:=CompareSQLTimeStamp(PSQLTimeStamp(subValue)^, PSQLTimeStamp(aValue)^);
end;

function DBCompareSQLTimeStampOffset(subValue, aValue: pointer; size: integer; options: TLocateOptions): LargeInt;
begin
  result:=CompareSQLTimeStampOffset(PSQLTimeStampOffset(subValue)^, PSQLTimeStampOffset(aValue)^);
end;

function DBCompareBytes(subValue, aValue: pointer; size: integer; options: TLocateOptions): LargeInt;
begin
  Result := CompareByte(subValue^, aValue^, size);
end;

function DBCompareVarBytes(subValue, aValue: pointer; size: integer; options: TLocateOptions): LargeInt;
var len1, len2: LongInt;
begin
  len1 := PWord(subValue)^;
  len2 := PWord(aValue)^;
  inc(subValue, sizeof(Word));
  inc(aValue, sizeof(Word));
  if len1 > len2 then
    Result := CompareByte(subValue^, aValue^, len2)
  else
    Result := CompareByte(subValue^, aValue^, len1);
  if Result = 0 then
    Result := len1 - len2;
end;

procedure unSetFieldIsNull(NullMask : pbyte;x : longint); //inline;
begin
  NullMask[x div 8] := (NullMask[x div 8]) and not (1 shl (x mod 8));
end;

procedure SetFieldIsNull(NullMask : pbyte;x : longint); //inline;
begin
  NullMask[x div 8] := (NullMask[x div 8]) or (1 shl (x mod 8));
end;

function GetFieldIsNull(NullMask : pbyte;x : longint) : boolean; //inline;
begin
  result := ord(NullMask[x div 8]) and (1 shl (x mod 8)) > 0
end;

function IndexCompareRecords(Rec1,Rec2 : pointer; ADBCompareRecs : TDBCompareStruct) : LargeInt;
var IndexFieldNr : Integer;
    IsNull1, IsNull2 : boolean;
begin
  for IndexFieldNr:=0 to length(ADBCompareRecs)-1 do with ADBCompareRecs[IndexFieldNr] do
    begin
    IsNull1:=GetFieldIsNull(rec1+NullBOff,FieldInd);
    IsNull2:=GetFieldIsNull(rec2+NullBOff,FieldInd);
    if IsNull1 and IsNull2 then
      Result := 0
    else if IsNull1 then
      Result := -1
    else if IsNull2 then
      Result := 1
    else
      Result := CompareFunc(Rec1+Off, Rec2+Off, Size, Options);

    if Result <> 0 then
      begin
      if Desc then
        Result := -Result;
      break;
      end;
    end;
end;

{ TCustomBufDataset.TBufDatasetIndex }

destructor TCustomBufDataset.TBufDatasetIndex.Destroy;
begin
  ClearIndex;
  inherited Destroy;
end;

procedure TCustomBufDataset.TBufDatasetIndex.Clearindex;
begin
  FreeAndNil(FBufferIndex);
end;

procedure TCustomBufDataset.TBufDatasetIndex.SetIndexProperties;
begin
  If not Assigned(FBufferIndex) then
    exit;
  FBufferIndex.IndNr:=Index;
  FBufferIndex.Name:=Name;
  FBufferIndex.FieldsName:=Fields;
  FBufferIndex.DescFields:=DescFields;
  FBufferIndex.CaseinsFields:=CaseInsFields;
  FBufferIndex.Options:=Options;
end;

function TCustomBufDataset.TBufDatasetIndex.MustBuild(aCurrent: TBufDatasetIndex): Boolean;
begin
  Result:=(FIndexType<>itDefault) and IsActiveIndex(aCurrent);
end;

function TCustomBufDataset.TBufDatasetIndex.IsActiveIndex(aCurrent: TBufDatasetIndex): Boolean;
begin
  Result:=Assigned(FBufferIndex) and ((FIndexType<>itCustom) or (Self=aCurrent));
end;


{ TCustomBufDataset.TBufDatasetIndexDefs }

function TCustomBufDataset.TBufDatasetIndexDefs.GetBufDatasetIndex(AIndex : Integer): TBufDatasetIndex;
begin
  Result:=Items[Aindex] as TBufDatasetIndex;
end;

function TCustomBufDataset.TBufDatasetIndexDefs.GetBufferIndex(AIndex : Integer): TBufIndex;
begin
  Result:=BufIndexdefs[AIndex].BufferIndex;
end;

constructor TCustomBufDataset.TBufDatasetIndexDefs.Create(aDataset: TDataset);
begin
  inherited Create(aDataset,aDataset,TBufDatasetIndex);
end;

function TCustomBufDataset.TBufDatasetIndexDefs.FindIndex(const IndexName: string): TBufDatasetIndex;

Var
  I: Integer;

begin
  I:=IndexOf(IndexName);
  if I<>-1 then
    Result:=BufIndexdefs[I]
  else
    Result:=Nil;
end;

{ ---------------------------------------------------------------------
    TCustomBufDataset
  ---------------------------------------------------------------------}

constructor TCustomBufDataset.Create(AOwner : TComponent);
begin
  Inherited Create(AOwner);
  FManualMergeChangeLog := False;
  FMaxIndexesCount:=2;
  FIndexes:=TBufDatasetIndexDefs.Create(Self);
  FAutoIncValue:=-1;
  SetLength(FUpdateBuffer,0);
  SetLength(FBlobBuffers,0);
  SetLength(FUpdateBlobBuffers,0);
  FParser := nil;
  FPacketRecords := 10;
  InvalidateFilteredRecs;
  ObjectView := True;
end;

procedure TCustomBufDataset.SetPacketRecords(aValue : integer);
begin
  if (aValue = -1) or (aValue > 0) then
    begin
    if (IndexFieldNames<>'') and (aValue<>-1) then
      DatabaseError(SInvPacketRecordsValueFieldNames)
    else
    if UniDirectional and (aValue=-1) then
      DatabaseError(SInvPacketRecordsValueUniDirectional)
    else
      FPacketRecords := aValue
    end
  else
    DatabaseError(SInvPacketRecordsValue);
end;

destructor TCustomBufDataset.Destroy;

begin
  if Active then Close;
  SetLength(FUpdateBuffer,0);
  SetLength(FBlobBuffers,0);
  SetLength(FUpdateBlobBuffers,0);
  ClearIndexes;
  FreeAndNil(FIndexes);
  inherited destroy;
end;

procedure TCustomBufDataset.FetchAll;
begin
  repeat
  until (getnextpacket < FPacketRecords) or (FPacketRecords = -1);
end;

{
// Code to dump raw dataset data, including indexes information, useful for debugging
  procedure DumpRawMem(const Data: pointer; ALength: PtrInt);
  var
    b: integer;
    s1,s2: string;
  begin
    s1 := '';
    s2 := '';
    for b := 0 to ALength-1 do
      begin
      s1 := s1 + ' ' + hexStr(pbyte(Data)[b],2);
      if PAnsiChar(Data)[b] in ['a'..'z','A'..'Z','1'..'9',' '..'/',':'..'@'] then
        s2 := s2 + PAnsiChar(Data)[b]
      else
        s2 := s2 + '.';
      if length(s2)=16 then
        begin
        write('    ',s1,'    ');
        writeln(s2);
        s1 := '';
        s2 := '';
        end;
      end;
    write('    ',s1,'    ');
    writeln(s2);
  end;

  procedure DumpRecord(Dataset: TCustomBufDataset; RecBuf: PBufRecLinkItem; RawData: boolean = false);
  var ptr: pointer;
      NullMask: pointer;
      FieldData: pointer;
      NullMaskSize: integer;
      i: integer;
  begin
    if RawData then
      DumpRawMem(RecBuf,Dataset.RecordSize)
    else
      begin
      ptr := RecBuf;
      NullMask:= ptr + (sizeof(TBufRecLinkItem)*Dataset.MaxIndexesCount);
      NullMaskSize := 1+(Dataset.Fields.Count-1) div 8;
      FieldData:= ptr + (sizeof(TBufRecLinkItem)*Dataset.MaxIndexesCount) +NullMaskSize;
      write('record: $',hexstr(ptr),'  nullmask: $');
      for i := 0 to NullMaskSize-1 do
        write(hexStr(byte((NullMask+i)^),2));
      write('=');
      for i := 0 to NullMaskSize-1 do
        write(binStr(byte((NullMask+i)^),8));
      writeln('%');
      for i := 0 to Dataset.MaxIndexesCount-1 do
        writeln('  ','Index ',inttostr(i),' Prior rec: ' + hexstr(pointer((ptr+(i*2)*sizeof(ptr))^)) + ' Next rec: ' + hexstr(pointer((ptr+((i*2)+1)*sizeof(ptr))^)));
      DumpRawMem(FieldData,Dataset.RecordSize-((sizeof(TBufRecLinkItem)*Dataset.MaxIndexesCount) +NullMaskSize));
      end;
  end;

  procedure DumpDataset(AIndex: TBufIndex;RawData: boolean = false);
  var RecBuf: PBufRecLinkItem;
  begin
    writeln('Dump records, order based on index ',AIndex.IndNr);
    writeln('Current record:',hexstr(AIndex.CurrentRecord));

    RecBuf:=(AIndex as TDoubleLinkedBufIndex).FFirstRecBuf;
    while RecBuf<>(AIndex as TDoubleLinkedBufIndex).FLastRecBuf do
      begin
      DumpRecord(AIndex.FDataset,RecBuf,RawData);
      RecBuf:=RecBuf[(AIndex as TDoubleLinkedBufIndex).IndNr].next;
      end;
  end;
}

procedure TCustomBufDataset.BuildIndex(AIndex: TBufIndex);

var PCurRecLinkItem : PBufRecLinkItem;
    p,l,q           : PBufRecLinkItem;
    i,k,psize,qsize : integer;
    myIdx,defIdx    : Integer;
    MergeAmount     : integer;
    PlaceQRec       : boolean;

    IndexFields     : TList;
    DescIndexFields : TList;
    CInsIndexFields : TList;

    Index0,
    DblLinkIndex    : TDoubleLinkedBufIndex;

  procedure PlaceNewRec(var e: PBufRecLinkItem; var esize: integer);
  begin
    if DblLinkIndex.FFirstRecBuf=nil then
     begin
     DblLinkIndex.FFirstRecBuf:=e;
     e[myIdx].prior:=nil;
     l:=e;
     end
   else
     begin
     l[myIdx].next:=e;
     e[myIdx].prior:=l;
     l:=e;
     end;
   e := e[myIdx].next;
   dec(esize);
  end;

begin
  if AIndex=FFilteredIndex then
    InvalidateFilteredRecs;
  // Build the DBCompareStructure
  // One AS is enough, and makes debugging easier.
  DblLinkIndex:=(AIndex as TDoubleLinkedBufIndex);
  Index0:=DefaultIndex.BufferIndex as TDoubleLinkedBufIndex;
  myIdx:=DblLinkIndex.IndNr;
  defIdx:=Index0.IndNr;
  with DblLinkIndex do
    begin
    IndexFields := TList.Create;
    DescIndexFields := TList.Create;
    CInsIndexFields := TList.Create;
    try
      GetFieldList(IndexFields,FieldsName);
      GetFieldList(DescIndexFields,DescFields);
      GetFieldList(CInsIndexFields,CaseinsFields);
      if IndexFields.Count=0 then
        DatabaseErrorFmt(SNoIndexFieldNameGiven,[DblLinkIndex.Name],Self);
      ProcessFieldsToCompareStruct(IndexFields, DescIndexFields, CInsIndexFields, Options, [], DBCompareStruct);
    finally
      CInsIndexFields.Free;
      DescIndexFields.Free;
      IndexFields.Free;
    end;
    end;

  // This simply copies the index...
  PCurRecLinkItem:=Index0.FFirstRecBuf;
  PCurRecLinkItem[myIdx].next := PCurRecLinkItem[defIdx].next;
  PCurRecLinkItem[myIdx].prior := PCurRecLinkItem[defIdx].prior;

  if PCurRecLinkItem <> Index0.FLastRecBuf then
    begin
    while PCurRecLinkItem[defIdx].next<>Index0.FLastRecBuf do
      begin
      PCurRecLinkItem:=PCurRecLinkItem[defIdx].next;

      PCurRecLinkItem[myIdx].next := PCurRecLinkItem[defIdx].next;
      PCurRecLinkItem[myIdx].prior := PCurRecLinkItem[defIdx].prior;
      end;
    end
  else
    // Empty dataset
    Exit;

  // Set FirstRecBuf and FCurrentRecBuf
  DblLinkIndex.FFirstRecBuf:=Index0.FFirstRecBuf;
  DblLinkIndex.FCurrentRecBuf:=DblLinkIndex.FFirstRecBuf;
  // Link in the FLastRecBuf that belongs to this index
  PCurRecLinkItem[myIdx].next:=DblLinkIndex.FLastRecBuf;
  DblLinkIndex.FLastRecBuf[myIdx].prior:=PCurRecLinkItem;

  // Mergesort. Used the algorithm as described here by Simon Tatham
  // http://www.chiark.greenend.org.uk/~sgtatham/algorithms/listsort.html
  // The comments in the code are from this website.

  // In each pass, we are merging lists of size K into lists of size 2K.
  // (Initially K equals 1.)
  k:=1;

  repeat

  // So we start by pointing a temporary pointer p at the head of the list,
  // and also preparing an empty list L which we will add elements to the end
  // of as we finish dealing with them.
  p := DblLinkIndex.FFirstRecBuf;
  DblLinkIndex.FFirstRecBuf := nil;
  q := p;
  MergeAmount := 0;

  // Then:
  // * If p is null, terminate this pass.
  while p <> DblLinkIndex.FLastRecBuf do
    begin

    //  * Otherwise, there is at least one element in the next pair of length-K
    //    lists, so increment the number of merges performed in this pass.
    inc(MergeAmount);

    //  * Point another temporary pointer, q, at the same place as p. Step q along
    //    the list by K places, or until the end of the list, whichever comes
    //    first. Let psize be the number of elements you managed to step q past.
    i:=0;
    while (i<k) and (q<>DblLinkIndex.FLastRecBuf) do
      begin
      inc(i);
      q := q[myIDx].next;
      end;
    psize :=i;

    //  * Let qsize equal K. Now we need to merge a list starting at p, of length
    //    psize, with a list starting at q of length at most qsize.
    qsize:=k;

    //  * So, as long as either the p-list is non-empty (psize > 0) or the q-list
    //    is non-empty (qsize > 0 and q points to something non-null):
    while (psize>0) or ((qsize>0) and (q <> DblLinkIndex.FLastRecBuf)) do
      begin
      //  * Choose which list to take the next element from. If either list
      //    is empty, we must choose from the other one. (By assumption, at
      //    least one is non-empty at this point.) If both lists are
      //    non-empty, compare the first element of each and choose the lower
      //    one. If the first elements compare equal, choose from the p-list.
      //    (This ensures that any two elements which compare equal are never
      //    swapped, so stability is guaranteed.)
      if (psize=0)  then
        PlaceQRec := true
      else if (qsize=0) or (q = DblLinkIndex.FLastRecBuf) then
        PlaceQRec := False
      else if IndexCompareRecords(p,q,DblLinkIndex.DBCompareStruct) <= 0 then
        PlaceQRec := False
      else
        PlaceQRec := True;

      //  * Remove that element, e, from the start of its list, by advancing
      //    p or q to the next element along, and decrementing psize or qsize.
      //  * Add e to the end of the list L we are building up.
      if PlaceQRec then
        PlaceNewRec(q,qsize)
      else
        PlaceNewRec(p,psize);
      end;

    //  * Now we have advanced p until it is where q started out, and we have
    //    advanced q until it is pointing at the next pair of length-K lists to
    //    merge. So set p to the value of q, and go back to the start of this loop.
    p:=q;
    end;

  // As soon as a pass like this is performed and only needs to do one merge, the
  // algorithm terminates, and the output list L is sorted. Otherwise, double the
  // value of K, and go back to the beginning.

  l[myIdx].next:=DblLinkIndex.FLastRecBuf;

  k:=k*2;

  until MergeAmount = 1;
  DblLinkIndex.FLastRecBuf[myIdx].next:=DblLinkIndex.FFirstRecBuf;
  DblLinkIndex.FLastRecBuf[myIdx].prior:=l;
end;

procedure TCustomBufDataset.BuildIndexes;

var
  i: integer;

begin
  for i:=0 to FIndexes.Count-1 do
    if BufIndexDefs[i].MustBuild(FCurrentIndexDef) then
      BuildIndex(BufIndexes[i]);
end;

procedure TCustomBufDataset.ClearIndexes;

var
  i:integer;

begin
  CheckInactive;
  For I:=0 to FIndexes.Count-1 do
    BufIndexDefs[i].Clearindex;
end;


function TCustomBufDataset.ArrayElementBuffer(aDef: TFieldDef; aBuffer: Pointer; aIndex: Integer): Pointer;

begin
  Result:=aBuffer+aIndex*(1+GetFieldSize(aDef.ChildDefs[0]))+1;
end;


procedure TCustomBufDataset.SetArrayElementNull(aDef: TFieldDef; aBuffer: Pointer; aIndex: Integer; aIsNull: Boolean);

begin
  PByte(ArrayElementBuffer(aDef,aBuffer,aIndex)-1)^:=Ord(not aIsNull);
end;


function TCustomBufDataset.GetArrayElementNull(aDef: TFieldDef; aBuffer: Pointer; aIndex: Integer): Boolean;

begin
  Result:=PByte(ArrayElementBuffer(aDef,aBuffer,aIndex)-1)^=0;
end;


procedure TCustomBufDataset.RemoveRecordFromIndexes(const ABookmark: TBufBookmark);

var
  i: integer;
  F : TBufDatasetIndex;

begin
  for i:=0 to FIndexes.Count-1 do
    begin
    F:=BufIndexDefs[i];
    if F.IsActiveIndex(FCurrentIndexDef) then
      F.BufferIndex.RemoveRecordFromIndex(ABookmark);
    end;
end;

function TCustomBufDataset.GetIndexDefs : TIndexDefs;

begin
  Result:=FIndexes;
end;

function TCustomBufDataset.GetCanModify: Boolean;
begin
  Result:=not (UniDirectional or ReadOnly);
  if Result and Assigned(DataSetField) then
    Result:=not DataSetField.ReadOnly and Assigned(DataSetField.DataSet) and DataSetField.DataSet.CanModify;
end;

function TCustomBufDataset.BufferOffset: integer;
begin
  // Returns the offset of data buffer in bufdataset record
  Result := sizeof(TBufRecLinkItem) * FMaxIndexesCount;
end;

function TCustomBufDataset.IntAllocRecordBuffer: TRecordBuffer;
begin
  // Note: Only the internal buffers of TDataset provide bookmark information
  result := AllocMem(FRecordSize+BufferOffset);
end;

function TCustomBufDataset.AllocRecordBuffer: TRecordBuffer;
begin
  result := AllocMem(FRecordSize + BookmarkSize + CalcFieldsSize);
  // The records are initialised, or else the fields of an empty, just-opened dataset
  // are not null
  InitRecord(result);
end;

procedure TCustomBufDataset.FreeRecordBuffer(var Buffer: TRecordBuffer);
begin
  ReAllocMem(Buffer,0);
end;

procedure TCustomBufDataset.ClearCalcFields(Buffer: TRecordBuffer);
begin
  if CalcFieldsSize > 0 then
    FillByte((Buffer+RecordSize)^,CalcFieldsSize,0);
end;

{ TBufFieldDefs }

class function TBufFieldDefs.FieldDefClass: TFieldDefClass;

begin
  Result:=TBufFieldDef;
end;


class function TCustomBufDataset.FieldDefsClass: TFieldDefsClass;

begin
  Result:=TBufFieldDefs;
end;


procedure TCustomBufDataset.InternalInitFieldDefs;
begin
  // Do nothing
end;

procedure TCustomBufDataset.InitUserIndexes;

var
  i : integer;

begin
  For I:=0 to FIndexes.Count-1 do
    if BufIndexDefs[i].IndexType=itNormal then
       InternalCreateIndex(BufIndexDefs[i]);
end;

procedure TCustomBufDataset.InternalOpen;

var
  IndexNr : integer;
  i : integer;
  aPacketReader : TDataPacketReader;
  aStream : TFileStream;
  doBind : boolean;

begin
  aPacketReader:=Nil;
  aStream:=Nil;
  if Assigned(DataSetField) then
    begin
    if Assigned(FPacketHandler) or (FileName<>'') then
      DatabaseError(SErrNestedNoFileName,Self);
    if not (DataSetField.DataSet is TCustomBufDataset) or not DataSetField.DataSet.Active then
      DatabaseError(SErrNestedParentInactive,Self);
    if (FieldDefs.Count=0) and Assigned(DataSetField.FieldDef) then
      FieldDefs.Assign(DataSetField.FieldDef.ChildDefs);
    if Fields.Count=0 then
      begin
      CreateFields;
      BindFields(True);
      end;
    if FAutoIncValue<1 then
      FAutoIncValue:=1;
    end;
  try
    if assigned(FPacketHandler) or (FileName<>'') then
      begin
      aPacketReader:=FPacketHandler;
      if FileName<>'' then
        begin
        aStream := TFileStream.Create(FileName, fmOpenRead);
        aPacketReader := GetPacketReader(dfDefault, aStream);
        end;
      IntLoadFieldDefsFromPacket(aPacketReader);
      end
    else
      begin
      // Issue 40450: At design time, create a dataset, set to active.
      // At runtime, open is called, but fields are not bound (this happens in createdataset)
      // So we check for unbound fields and bind them if needed.
      // Do not call bindfields unconditionally, because descendants may have called it.
      I:=0;
      DoBind:=AddInternalCalcFieldDefs;
      While (Not DoBind) and (I<Fields.Count) do
        begin
        DoBind:=Fields[i].FieldNo=0;
        Inc(I);
        end;
      if DoBind then
        BindFields(True);
      end;
    // This checks if the dataset is actually created (by calling CreateDataset,
    // or reading from a stream in some other way implemented by a descendent)
    // If there are less fields than FieldDefs we know for sure that the dataset
    // is not (correctly) created.

    // If there are constant expressions in the select statement (for PostgreSQL)
    // they are of type ftUnknown (in FieldDefs), and are not created (in Fields).
    // So Fields.Count < FieldDefs.Count in this case
    // See mantis #22030

    //  if Fields.Count<FieldDefs.Count then
    if (Fields.Count = 0) or (FieldDefs.Count=0) then
      DatabaseError(SErrNoDataset);
    // search for autoinc field
    FAutoIncField:=nil;
    if FAutoIncValue>-1 then
    begin
      for i := 0 to Fields.Count-1 do
        if (Fields[i] is TAutoIncField) or (Fields[i] is TUnsignedAutoIncField) then
        begin
          FAutoIncField := Fields[i];
          Break;
        end;
    end;

    InitDefaultIndexes;
    InitUserIndexes;
    If FIndexName<>'' then
      FCurrentIndexDef:=TBufDatasetIndex(FIndexes.Find(FIndexName));
    CalcRecordSize;

    FBRecordCount := 0;
    InvalidateFilteredRecs;

    for IndexNr:=0 to FIndexes.Count-1 do
      if Assigned(BufIndexdefs[IndexNr]) then
        With BufIndexes[IndexNr] do
          InitialiseSpareRecord(IntAllocRecordBuffer);

    if (FIndexName = '') and (FIndexFieldNames<>'') then
      BuildCustomIndex;

    FAllPacketsFetched := False;

    FOpen:=True;

    // parse filter expression
    ParseFilter(Filter);

    if assigned(aPacketReader) then
      IntLoadRecordsFromPacket(aPacketReader)
    else if Assigned(DataSetField) then
      LoadNestedRecords;
  finally
    // We created reader locally here.
    if assigned(aStream) then
      FreeAndNil(aPacketReader);
    FreeAndNil(aStream);
  end;
end;

procedure TCustomBufDataset.DoBeforeClose;
begin
  inherited DoBeforeClose;
  if (FFileName<>'') then
    SaveToFile(FFileName,dfDefault);
end;

procedure TCustomBufDataset.InternalClose;

var
  i,r  : integer;
  iGetResult : TGetResult;
  pc : TRecordBuffer;
  CurBufIndex: TBufDatasetIndex;

begin
  Inc(FRecordGeneration);
  FOpen:=False;
  FReadFromFile:=False;
  FBRecordCount:=0;
  InvalidateFilteredRecs;
  FFilteredIndex:=nil;
  FFilteredLastRec:=nil;
  FFilteredCount:=0;
  SetLength(FFilteredRecs,0);
  SetLength(FFilteredPositions,0);
  if (FIndexes.Count>0) then
    with DefaultBufferIndex do
      if IsInitialized then
        begin
        iGetResult:=ScrollFirst;
        while iGetResult = grOK do
          begin
          pc:=pointer(CurrentRecord);
          iGetResult:=ScrollForward;
          FreeRecordBuffer(pc);
          end;
        end;

  for r := 0 to FIndexes.Count-1 do
    if Assigned(FIndexes.BufIndexes[r]) then
      with FIndexes.BufIndexes[r] do
        if IsInitialized then
          begin
          pc:=SpareRecord;
          ReleaseSpareRecord;
          FreeRecordBuffer(pc);
          end;

  if Length(FUpdateBuffer) > 0 then
    begin
    for r := 0 to length(FUpdateBuffer)-1 do with FUpdateBuffer[r] do
      begin
      if assigned(OldValuesBuffer) then
        FreeRecordBuffer(OldValuesBuffer);
      if (UpdateKind = ukDelete) and assigned(BookmarkData.BookmarkData) then
        FreeRecordBuffer(TRecordBuffer(BookmarkData.BookmarkData));
      end;
    end;
  SetLength(FUpdateBuffer,0);

  for r := 0 to High(FBlobBuffers) do
    FreeBlobBuffer(FBlobBuffers[r]);
  for r := 0 to High(FUpdateBlobBuffers) do
    FreeBlobBuffer(FUpdateBlobBuffers[r]);
  SetLength(FBlobBuffers,0);
  SetLength(FUpdateBlobBuffers,0);
  SetLength(FFieldBufPositions,0);
  SetLength(FNestedAutoIncValues,0);
  FreeVariantBuffers;
  if FAutoIncValue>-1 then FAutoIncValue:=1;
  if assigned(FParser) then FreeAndNil(FParser);
  For I:=FIndexes.Count-1 downto 0 do
    begin
    CurBufIndex:=BufIndexDefs[i];
    if (CurBufIndex.IndexType in [itDefault,itCustom]) or (CurBufIndex.DiscardOnClose) then
      begin
      if FCurrentIndexDef=CurBufIndex then
        FCurrentIndexDef:=nil;
      CurBufIndex.Free;
      end
    else
      FreeAndNil(CurBufIndex.FBufferIndex);
    end;
end;

procedure TCustomBufDataset.InternalFirst;

begin
  with CurrentIndexBuf do
    // if FCurrentRecBuf = FLastRecBuf then the dataset is just opened and empty
    // in which case InternalFirst should do nothing (bug 7211)
    SetToFirstRecord;
end;

procedure TCustomBufDataset.InternalLast;
begin
  FetchAll;
  with CurrentIndexBuf do
    SetToLastRecord;
end;

procedure TCustomBufDataset.CopyFromDataset(DataSet: TDataSet; CopyData: Boolean);

Const
  UseStreams = ftBlobTypes;

Var
  I  : Integer;
  F,F1,F2 : TField;
  L1,L2  : TList;
  N : String;
  OriginalPosition: TBookMark;
  S : TMemoryStream;
  cp: TSystemCodePage;

begin
  For I:=0 to Dataset.FieldCount-1 do
    if Dataset.Fields[I] is TDataSetField then
      DatabaseErrorFmt(SErrNestedCopy,[Dataset.Fields[I].FieldName],Self);
  Close;
  Fields.Clear;
  FieldDefs.Clear;
  For I:=0 to Dataset.FieldCount-1 do
    begin
    F:=Dataset.Fields[I];
    if (F is TStringField) then
      cp := TStringField(F).CodePage
    else
      cp := CP_ACP;
    FieldDefs.Add(F.FieldName,F.DataType,F.Size,-1,F.Required,False,F.FieldNo,cp);
    end;
  CreateDataset;
  L1:=Nil;
  L2:=Nil;
  S:=Nil;
  If CopyData then
    try
      L1:=TList.Create;
      L2:=TList.Create;
      Open;
      For I:=0 to FieldDefs.Count-1 do
        begin
        N:=FieldDefs[I].Name;
        F1:=FieldByName(N);
        F2:=DataSet.FieldByName(N);
        L1.Add(F1);
        L2.Add(F2);
        If (FieldDefs[I].DataType in UseStreams) and (S=Nil) then
          S:=TMemoryStream.Create;
        end;
      DisableControls;
      Dataset.DisableControls;
      OriginalPosition:=Dataset.GetBookmark;
      Try
        Dataset.Open;
        Dataset.First;
        While not Dataset.EOF do
          begin
          Append;
          For I:=0 to L1.Count-1 do
            begin
            F1:=TField(L1[i]);
            F2:=TField(L2[I]);
            If Not F2.IsNull then
              Case F1.DataType of
                 ftFixedChar,
                 ftString   : F1.AsString:=F2.AsString;
                 ftFixedWideChar,
                 ftWideString : F1.AsWideString:=F2.AsWideString;
                 ftBoolean  : F1.AsBoolean:=F2.AsBoolean;
                 ftFloat    : F1.AsFloat:=F2.AsFloat;
                 ftShortInt,
                 ftByte,
                 ftAutoInc,
                 ftSmallInt,
                 ftInteger  : F1.AsInteger:=F2.AsInteger;
                 ftLargeInt : F1.AsLargeInt:=F2.AsLargeInt;
                 ftLongWord : F1.AsLongWord:=F2.AsLongWord;
                 ftDate     : F1.AsDateTime:=F2.AsDateTime;
                 ftTime     : F1.AsDateTime:=F2.AsDateTime;
                 ftDateTime : F1.AsDateTime:=F2.AsDateTime;
                 ftTimeStamp,
                 ftOraTimeStamp    : F1.AsSQLTimeStamp:=F2.AsSQLTimeStamp;
                 ftTimeStampOffset : F1.AsSQLTimeStampOffset:=F2.AsSQLTimeStampOffset;
                 ftCurrency : F1.AsCurrency:=F2.AsCurrency;
                 ftBCD,
                 ftFmtBCD   : F1.AsBCD:=F2.AsBCD;
                 ftExtended : F1.AsExtended:=F2.AsExtended;
                 ftSingle   : F1.AsSingle:=F2.AsSingle;
            else
              if (F1.DataType in UseStreams) then
                begin
                S.Clear;
                TBlobField(F2).SaveToStream(S);
                S.Position:=0;
                TBlobField(F1).LoadFromStream(S);
                end
              else
                F1.AsString:=F2.AsString;
            end;
          end;
          Try
            Post;
          except
            Cancel;
            Raise;
          end;
          Dataset.Next;
          end;
      Finally
        DataSet.GotoBookmark(OriginalPosition); //Return to original record
        Dataset.EnableControls;
        EnableControls;
      end;
    finally
      L2.Free;
      l1.Free;
      S.Free;
    end;
end;

{ TBufIndex }

constructor TBufIndex.Create(const ADataset: TCustomBufDataset);
begin
  inherited create;
  FDataset := ADataset;
end;

function TBufIndex.BookmarkValid(const ABookmark: PBufBookmark): boolean;
begin
  Result := assigned(ABookmark) and assigned(ABookmark^.BookmarkData);
end;

function TBufIndex.CompareBookmarks(const ABookmark1, ABookmark2: PBufBookmark): integer;
begin
  Result := 0;
end;

function TBufIndex.SameBookmarks(const ABookmark1, ABookmark2: PBufBookmark): boolean;
begin
  Result := Assigned(ABookmark1) and Assigned(ABookmark2) and (CompareBookmarks(ABookmark1, ABookmark2) = 0);
end;

function TBufIndex.GetRecord(ABookmark: PBufBookmark; GetMode: TGetMode): TGetResult;
begin
  Result := grError;
end;

{ TDoubleLinkedBufIndex }

function TDoubleLinkedBufIndex.GetBookmarkSize: integer;
begin
  Result:=sizeof(TBufBookmark);
end;

function TDoubleLinkedBufIndex.GetCurrentBuffer: Pointer;
begin
  Result := pointer(FCurrentRecBuf) + FDataset.BufferOffset;
end;

function TDoubleLinkedBufIndex.GetCurrentRecord: TRecordBuffer;
begin
  Result := TRecordBuffer(FCurrentRecBuf);
end;

function TDoubleLinkedBufIndex.GetIsInitialized: boolean;
begin
  Result := (FFirstRecBuf<>nil);
end;

function TDoubleLinkedBufIndex.GetSpareBuffer: TRecordBuffer;
begin
  Result := pointer(FLastRecBuf) + FDataset.BufferOffset;
end;

function TDoubleLinkedBufIndex.GetSpareRecord: TRecordBuffer;
begin
  Result := TRecordBuffer(FLastRecBuf);
end;

function TDoubleLinkedBufIndex.ScrollBackward: TGetResult;
begin
  if not assigned(FCurrentRecBuf[IndNr].prior) then
    begin
    Result := grBOF;
    end
  else
    begin
    Result := grOK;
    FCurrentRecBuf := FCurrentRecBuf[IndNr].prior;
    end;
end;

function TDoubleLinkedBufIndex.ScrollForward: TGetResult;
begin
  if (FCurrentRecBuf = FLastRecBuf) or // just opened
     (FCurrentRecBuf[IndNr].next = FLastRecBuf) then
    result := grEOF
  else
    begin
    FCurrentRecBuf := FCurrentRecBuf[IndNr].next;
    Result := grOK;
    end;
end;

function TDoubleLinkedBufIndex.GetCurrent: TGetResult;
begin
  if FFirstRecBuf = FLastRecBuf then
    Result := grError
  else
    begin
    Result := grOK;
    if FCurrentRecBuf = FLastRecBuf then
      FCurrentRecBuf:=FLastRecBuf[IndNr].prior;
    end;
end;

function TDoubleLinkedBufIndex.ScrollFirst: TGetResult;
begin
  FCurrentRecBuf:=FFirstRecBuf;
  if (FCurrentRecBuf = FLastRecBuf) then
    result := grEOF
  else
    result := grOK;
end;

procedure TDoubleLinkedBufIndex.ScrollLast;
begin
  FCurrentRecBuf:=FLastRecBuf;
end;

function TDoubleLinkedBufIndex.GetRecord(ABookmark: PBufBookmark; GetMode: TGetMode): TGetResult;
var ARecord : PBufRecLinkItem;
begin
  Result := grOK;
  case GetMode of
    gmPrior:
      begin
      if assigned(ABookmark^.BookmarkData) then
        ARecord := ABookmark^.BookmarkData[IndNr].prior
      else
        ARecord := nil;
      if not assigned(ARecord) then
        Result := grBOF;
      end;
    gmNext:
      begin
      if assigned(ABookmark^.BookmarkData) then
        ARecord := ABookmark^.BookmarkData[IndNr].next
      else
        ARecord := FFirstRecBuf;
      end;
    else
      Result := grError;
  end;

  if ARecord = FLastRecBuf then
    Result := grEOF;
  // store into BookmarkData pointer to prior/next record
  ABookmark^.BookmarkData:=ARecord;
end;

procedure TDoubleLinkedBufIndex.SetToFirstRecord;
begin
  FLastRecBuf[IndNr].next:=FFirstRecBuf;
  FCurrentRecBuf := FLastRecBuf;
end;

procedure TDoubleLinkedBufIndex.SetToLastRecord;
begin
  if FLastRecBuf <> FFirstRecBuf then FCurrentRecBuf := FLastRecBuf;
end;

procedure TDoubleLinkedBufIndex.StoreCurrentRecord;
begin
  FStoredRecBuf:=FCurrentRecBuf;
end;

procedure TDoubleLinkedBufIndex.RestoreCurrentRecord;
begin
  FCurrentRecBuf:=FStoredRecBuf;
end;

procedure TDoubleLinkedBufIndex.DoScrollForward;
begin
  FCurrentRecBuf := FCurrentRecBuf[IndNr].next;
end;

procedure TDoubleLinkedBufIndex.StoreCurrentRecIntoBookmark(const ABookmark: PBufBookmark);
begin
  ABookmark^.BookmarkData:=FCurrentRecBuf;
end;

procedure TDoubleLinkedBufIndex.StoreSpareRecIntoBookmark(
  const ABookmark: PBufBookmark);
begin
  ABookmark^.BookmarkData:=FLastRecBuf;
end;

procedure TDoubleLinkedBufIndex.GotoBookmark(const ABookmark : PBufBookmark);
begin
  FCurrentRecBuf := ABookmark^.BookmarkData;
end;

function TDoubleLinkedBufIndex.CompareBookmarks(const ABookmark1,ABookmark2: PBufBookmark): integer;
var ARecord1, ARecord2 : PBufRecLinkItem;
begin
  // valid bookmarks expected
  // estimate result using memory addresses of records
  Result := ABookmark1^.BookmarkData - ABookmark2^.BookmarkData;
  if Result = 0 then
    Exit
  else if Result < 0 then
  begin
    Result   := -1;
    ARecord1 := ABookmark1^.BookmarkData;
    ARecord2 := ABookmark2^.BookmarkData;
  end
  else
  begin
    Result   := +1;
    ARecord1 := ABookmark2^.BookmarkData;
    ARecord2 := ABookmark1^.BookmarkData;
  end;
  // if we need relative position of records with given bookmarks we must
  // traverse through index until we reach lower bookmark or 1st record
  while assigned(ARecord2) and (ARecord2 <> ARecord1) and (ARecord2 <> FFirstRecBuf) do
    ARecord2 := ARecord2[IndNr].prior;
  // if we found lower bookmark as first, then estimated position is correct
  if ARecord1 <> ARecord2 then
    Result := -Result;
end;

function TDoubleLinkedBufIndex.SameBookmarks(const ABookmark1, ABookmark2: PBufBookmark): boolean;
begin
  Result := Assigned(ABookmark1) and Assigned(ABookmark2) and (ABookmark1^.BookmarkData = ABookmark2^.BookmarkData);
end;

procedure TDoubleLinkedBufIndex.InitialiseIndex;
begin
  // Do nothing
end;

function TDoubleLinkedBufIndex.CanScrollForward: Boolean;
begin
  if (FCurrentRecBuf[IndNr].next = FLastRecBuf) then
    Result := False
  else
    Result := True;
end;

procedure TDoubleLinkedBufIndex.InitialiseSpareRecord(const ASpareRecord : TRecordBuffer);
begin
  FFirstRecBuf := pointer(ASpareRecord);
  FLastRecBuf := FFirstRecBuf;
  FLastRecBuf[IndNr].prior:=nil;
  FLastRecBuf[IndNr].next:=FLastRecBuf;
  FCurrentRecBuf := FLastRecBuf;
end;

procedure TDoubleLinkedBufIndex.ReleaseSpareRecord;
begin
  FFirstRecBuf:= nil;
end;

function TDoubleLinkedBufIndex.GetRecNo: Longint;
var ARecord : PBufRecLinkItem;
begin
  ARecord := FCurrentRecBuf;
  Result := 1;
  while ARecord <> FFirstRecBuf do
    begin
    inc(Result);
    ARecord := ARecord[IndNr].prior;
    end;
end;

procedure TDoubleLinkedBufIndex.SetRecNo(ARecNo: Longint);
var ARecord : PBufRecLinkItem;
begin
  ARecord := FFirstRecBuf;
  while (ARecNo > 1) and (ARecord <> FLastRecBuf) do
    begin
    dec(ARecNo);
    ARecord := ARecord[IndNr].next;
    end;
  FCurrentRecBuf := ARecord;
end;

procedure TDoubleLinkedBufIndex.BeginUpdate;

begin
  if FCurrentRecBuf = FLastRecBuf then
    FCursOnFirstRec := True
  else
    FCursOnFirstRec := False;
end;

procedure TDoubleLinkedBufIndex.AddRecord;
var ARecord: TRecordBuffer;
begin
  ARecord := FDataset.IntAllocRecordBuffer;
  FLastRecBuf[IndNr].next := pointer(ARecord);
  FLastRecBuf[IndNr].next[IndNr].prior := FLastRecBuf;

  FLastRecBuf := FLastRecBuf[IndNr].next;
end;

procedure TDoubleLinkedBufIndex.InsertRecordBeforeCurrentRecord(const ARecord: TRecordBuffer);
var ANewRecord : PBufRecLinkItem;
begin
  ANewRecord:=PBufRecLinkItem(ARecord);
  ANewRecord[IndNr].prior:=FCurrentRecBuf[IndNr].prior;
  ANewRecord[IndNr].Next:=FCurrentRecBuf;

  if FCurrentRecBuf=FFirstRecBuf then
    begin
    FFirstRecBuf:=ANewRecord;
    ANewRecord[IndNr].prior:=nil;
    end
  else
    ANewRecord[IndNr].Prior[IndNr].next:=ANewRecord;
  ANewRecord[IndNr].next[IndNr].prior:=ANewRecord;
end;

procedure TDoubleLinkedBufIndex.RemoveRecordFromIndex(const ABookmark : TBufBookmark);
var ARecord : PBufRecLinkItem;
begin
  ARecord := ABookmark.BookmarkData;
  if ARecord = FCurrentRecBuf then DoScrollForward;
  if ARecord <> FFirstRecBuf then
    ARecord[IndNr].prior[IndNr].next := ARecord[IndNr].next
  else
    begin
    FFirstRecBuf := ARecord[IndNr].next;
    FLastRecBuf[IndNr].next := FFirstRecBuf;
    end;
  ARecord[IndNr].next[IndNr].prior := ARecord[IndNr].prior;
end;

procedure TDoubleLinkedBufIndex.OrderCurrentRecord;
var ARecord: PBufRecLinkItem;
    ABookmark: TBufBookmark;
begin
  // all records except current are already sorted
  // check prior records
  ARecord := FCurrentRecBuf;
  repeat
    ARecord := ARecord[IndNr].prior;
  until not assigned(ARecord) or (IndexCompareRecords(ARecord, FCurrentRecBuf, DBCompareStruct) <= 0);
  if assigned(ARecord) then
    ARecord := ARecord[IndNr].next
  else
    ARecord := FFirstRecBuf;
  if ARecord = FCurrentRecBuf then
  begin
    // prior record is less equal than current
    // check next records
    repeat
      ARecord := ARecord[IndNr].next;
    until (ARecord=FLastRecBuf) or (IndexCompareRecords(ARecord, FCurrentRecBuf, DBCompareStruct) >= 0);
    if ARecord = FCurrentRecBuf[IndNr].next then
      Exit; // current record is on proper position
  end;
  StoreCurrentRecIntoBookmark(@ABookmark);
  RemoveRecordFromIndex(ABookmark);
  FCurrentRecBuf := ARecord;
  InsertRecordBeforeCurrentRecord(TRecordBuffer(ABookmark.BookmarkData));
  GotoBookmark(@ABookmark);
end;

procedure TDoubleLinkedBufIndex.EndUpdate;
begin
  FLastRecBuf[IndNr].next := FFirstRecBuf;
  if FCursOnFirstRec then FCurrentRecBuf:=FLastRecBuf;
end;

procedure TCustomBufDataset.CurrentRecordToBuffer(Buffer: TRecordBuffer);
var ABookMark : PBufBookmark;
begin
  with CurrentIndexBuf do
    begin
    move(CurrentBuffer^,buffer^,FRecordSize);
    ABookMark:=PBufBookmark(Buffer + FRecordSize);
    ABookmark^.BookmarkFlag:=bfCurrent;
    StoreCurrentRecIntoBookmark(ABookMark);
    end;

  GetCalcFields(Buffer);
end;

procedure TCustomBufDataset.SetBufUniDirectional(const AValue: boolean);
begin
  CheckInactive;
  if (AValue<>IsUniDirectional) then
    begin
    SetUniDirectional(AValue);
    ClearIndexes;
    if IsUniDirectional then
      FPacketRecords := 1; // UniDirectional dataset does not allow FPacketRecords<0
    end;
end;

function TCustomBufDataset.DefaultIndex: TBufDatasetIndex;
begin
  Result:=FDefaultIndex;
  if Result=Nil then
    Result:=FIndexes.FindIndex(SDefaultIndex);
end;

function TCustomBufDataset.DefaultBufferIndex: TBufIndex;
begin
  if Assigned(DefaultIndex) then
    Result:=DefaultIndex.BufferIndex
  else
    Result:=Nil;
end;

procedure TCustomBufDataset.SetReadOnly(AValue: Boolean);
begin
  FReadOnly:=AValue;
end;

function TCustomBufDataset.GetRecord(Buffer: TRecordBuffer; GetMode: TGetMode; DoCheck: Boolean): TGetResult;

var Acceptable : Boolean;
    SavedState : TDataSetState;

begin
  Result := grOK;
  with CurrentIndexBuf do
    repeat
    Acceptable := True;
    case GetMode of
      gmPrior : Result := ScrollBackward;
      gmCurrent : Result := GetCurrent;
      gmNext : begin
               if not CanScrollForward and (getnextpacket = 0) then
                 Result := grEOF
               else
                 begin
                 Result := grOK;
                 DoScrollForward;
                 end;
               end;
    end;

    if Result = grOK then
      begin
      CurrentRecordToBuffer(Buffer);

      if Filtered then
        begin
        FFilterBuffer := Buffer;
        SavedState := SetTempState(dsFilter);
        try
          DoFilterRecord(Acceptable);
          if (GetMode = gmCurrent) and not Acceptable then
            begin
            Acceptable := True;
            Result := grError;
            end;
        finally
          RestoreState(SavedState);
        end;
        end;
      end
    else if (Result = grError) and DoCheck then
      DatabaseError('No record');
    until Acceptable;
end;

function TCustomBufDataset.GetActiveRecordUpdateBuffer : boolean;

var ABookmark : TBufBookmark;

begin
  GetBookmarkData(ActiveBuffer,@ABookmark);
  result := GetRecordUpdateBufferCached(ABookmark);
end;

function TCustomBufDataset.GetCurrentIndexBuf: TBufIndex;
begin
  if Assigned(FCurrentIndexDef) then
    Result:=FCurrentIndexDef.BufferIndex
  else
    Result:=Nil;
end;

function TCustomBufDataset.GetBufIndex(Aindex : Integer): TBufIndex;
begin
  Result:=FIndexes.BufIndexes[AIndex]
end;

function TCustomBufDataset.GetBufIndexDef(Aindex : Integer): TBufDatasetIndex;
begin
  Result:=FIndexes.BufIndexdefs[AIndex]
end;

procedure TCustomBufDataset.ProcessFieldsToCompareStruct(const AFields, ADescFields, ACInsFields: TList;
      const AIndexOptions: TIndexOptions; const ALocateOptions: TLocateOptions; out ACompareStruct: TDBCompareStruct);
var i: integer;
    AField: TField;
    ACompareRec: TDBCompareRec;
begin
  SetLength(ACompareStruct, AFields.Count);
  for i:=0 to high(ACompareStruct) do
    begin
    AField := TField(AFields[i]);
    if (AField.FieldDefListIndex >= 0) or (AField is TObjectField) then
      DatabaseErrorFmt(SErrIndexBasedOnInvField, [AField.FullName, Fieldtypenames[AField.DataType]]);

    case AField.DataType of
      ftString, ftFixedChar, ftGuid:
        ACompareRec.CompareFunc := @DBCompareText;
      ftWideString, ftFixedWideChar:
        ACompareRec.CompareFunc := @DBCompareWideText;
      ftSmallint:
        ACompareRec.CompareFunc := @DBCompareSmallInt;
      ftInteger, ftAutoInc:
        ACompareRec.CompareFunc := @DBCompareInt;
      ftLargeint, ftBCD:
        ACompareRec.CompareFunc := @DBCompareLargeInt;
      ftWord:
        ACompareRec.CompareFunc := @DBCompareWord;
      ftBoolean:
        ACompareRec.CompareFunc := @DBCompareByte;
      ftDate, ftTime, ftDateTime,
      ftFloat, ftCurrency:
        ACompareRec.CompareFunc := @DBCompareDouble;
      ftFmtBCD:
        ACompareRec.CompareFunc := @DBCompareBCD;
      ftTimeStamp, ftOraTimeStamp:
        ACompareRec.CompareFunc := @DBCompareSQLTimeStamp;
      ftTimeStampOffset:
        ACompareRec.CompareFunc := @DBCompareSQLTimeStampOffset;
      ftVarBytes:
        ACompareRec.CompareFunc := @DBCompareVarBytes;
      ftBytes:
        ACompareRec.CompareFunc := @DBCompareBytes;
    else
      DatabaseErrorFmt(SErrIndexBasedOnInvField, [AField.FieldName,Fieldtypenames[AField.DataType]]);
    end;

    ACompareRec.Off:=BufferOffset + FFieldBufPositions[AField.FieldNo-1];
    ACompareRec.NullBOff:=BufferOffset;

    ACompareRec.FieldInd:=AField.FieldNo-1;
    ACompareRec.Size:=GetFieldSize(FieldDefs[ACompareRec.FieldInd]);

    ACompareRec.Desc := ixDescending in AIndexOptions;
    if assigned(ADescFields) then
      ACompareRec.Desc := ACompareRec.Desc and (ADescFields.IndexOf(AField)>-1);

    ACompareRec.Options := ALocateOptions;
    if assigned(ACInsFields) and (ACInsFields.IndexOf(AField)>-1) then
      ACompareRec.Options := ACompareRec.Options + [loCaseInsensitive];

    ACompareStruct[i] := ACompareRec;
    end;
end;


procedure TCustomBufDataset.InitDefaultIndexes;

{
  This procedure makes sure there are 2 default indexes:
  DEFAULT_ORDER, which is simply the order in which the server records arrived.
  CUSTOM_ORDER, which is an internal index to accommodate the 'IndexFieldNames' property.
}

Var
  FD,FC : TBufDatasetIndex;

begin
  // Default index
  FD:=FIndexes.FindIndex(SDefaultIndex);
  if (FD=Nil) then
    begin
    FD:=InternalAddIndex(SDefaultIndex,'',[],'','');
    FD.IndexType:=itDefault;
    FD.FDiscardOnClose:=True;
    end
// Not sure about this. For the moment we leave it in comment
{  else if FD.BufferIndex=Nil then
    InternalCreateIndex(FD)}
    ;

  FCurrentIndexDef:=FD;
  // Custom index
  if not IsUniDirectional then
    begin
    FC:=Findexes.FindIndex(SCustomIndex);
    if (FC=Nil) then
      begin
      FC:=InternalAddIndex(SCustomIndex,'',[],'','');
      FC.IndexType:=itCustom;
      FC.FDiscardOnClose:=True;
      end
    // Not sure about this. For the moment we leave it in comment
{    else if FD.BufferIndex=Nil then
      InternalCreateIndex(FD)}
      ;
    end;
  BookmarkSize:=CurrentIndexBuf.BookmarkSize;
end;

procedure TCustomBufDataset.AddIndex(const AName, AFields : string; AOptions : TIndexOptions; const ADescFields: string = '';
  const ACaseInsFields: string = '');

Var
  F : TBufDatasetIndex;

begin
  CheckBiDirectional;
  if (AFields='') then
    DatabaseError(SNoIndexFieldNameGiven,Self);
  if Active and (FIndexes.Count=FMaxIndexesCount) then
    DatabaseError(SMaxIndexes,Self);
  // If not all packets are fetched, you can not sort properly.
  if not Active then
    FPacketRecords:=-1;
  F:=InternalAddIndex(AName,AFields,AOptions,ADescFields,ACaseInsFields);
  F.FDiscardOnClose:=Active;
end;

Function TCustomBufDataset.InternalAddIndex(const AName, AFields : string; AOptions : TIndexOptions; const ADescFields: string;
                                         const ACaseInsFields: string) : TBufDatasetIndex;

Var
  F : TBufDatasetIndex;

begin
  F:=FIndexes.AddIndexDef as TBufDatasetIndex;
  F.Name:=AName;
  F.Fields:=AFields;
  F.Options:=AOptions;
  F.DescFields:=ADescFields;
  F.CaseInsFields:=ACaseInsFields;
  InternalCreateIndex(F);
  Result:=F;
end;

procedure TCustomBufDataset.InternalCreateIndex(F : TBufDataSetIndex);

Var
  B : TBufIndex;
begin
  if Active and not Refreshing then
    FetchAll;
  if IsUniDirectional then
    B:=TUniDirectionalBufIndex.Create(self)
  else
    B:=TDoubleLinkedBufIndex.Create(self);
  F.FBufferIndex:=B;
  with B do
    begin
    InitialiseIndex;
    F.SetIndexProperties;
    end;
  if Active  then
    begin
    if not Refreshing then
      B.InitialiseSpareRecord(IntAllocRecordBuffer);
    if (F.Fields<>'') then
      BuildIndex(B);
    end
  else
    if (FIndexes.Count+2>FMaxIndexesCount) then
      FMaxIndexesCount:=FIndexes.Count+2; // Custom+Default order
end;

procedure TCustomBufDataset.CreateIndexWhileActive(F: TBufDataSetIndex);

begin
  CheckBiDirectional;
  if (F.Fields='') then
    DatabaseErrorFmt(SNoIndexFieldNameGiven,[F.Name],Self);
  if (F.Index>=FMaxIndexesCount) then
    DatabaseError(SMaxIndexes,Self);
  InternalCreateIndex(F);
  FPacketRecords:=-1;
end;


class function TCustomBufDataset.DefaultReadFileFormat: TDataPacketFormat;
begin
  Result:=dfAny;
end;

class function TCustomBufDataset.DefaultWriteFileFormat: TDataPacketFormat;
begin
  Result:=dfBinary;
end;

class function TCustomBufDataset.DefaultPacketClass: TDataPacketReaderClass;
begin
  Result:=TFpcBinaryDatapacketHandler;
end;

function TCustomBufDataset.CreateDefaultPacketReader(aStream : TStream): TDataPacketReader;
begin
  Result:=DefaultPacketClass.Create(Self,aStream);
end;


procedure TCustomBufDataset.SetIndexFieldNames(const AValue: String);

begin
  FIndexFieldNames:=AValue;
  if (AValue='') then
    begin
    FCurrentIndexDef:=FIndexes.FindIndex(SDefaultIndex);
    Exit;
    end;
  if Active then
    BuildCustomIndex;
end;

procedure TCustomBufDataset.BuildCustomIndex;

var
  i, p: integer;
  s: string;
  SortFields, DescFields: string;
  F : TBufDatasetIndex;

begin
  F:=FIndexes.FindIndex(SCustomIndex);
  if (F=Nil) then
    InitDefaultIndexes;
  F:=FIndexes.FindIndex(SCustomIndex);
  SortFields := '';
  DescFields := '';
  for i := 1 to WordCount(FIndexFieldNames, [Limiter]) do
    begin
      s := ExtractDelimited(i, FIndexFieldNames, [Limiter]);
      p := Pos(Desc, s);
      if p>0 then
      begin
        system.Delete(s, p, LenDesc);
        DescFields := DescFields + Limiter + Trim(s);
      end;
      SortFields := SortFields + Limiter + Trim(s);
    end;
  if (Length(SortFields)>0) and (SortFields[1]=Limiter) then
    system.Delete(SortFields,1,1);
  if (Length(DescFields)>0) and (DescFields[1]=Limiter) then
    system.Delete(DescFields,1,1);
  F.Fields:=SortFields;
  F.DescFields:=DescFields;
  if DescFields<>'' then
    F.Options:=[ixDescending]
  else
    F.Options:=[];
  FCurrentIndexDef:=F;
  F.SetIndexProperties;
  if Active then
    begin
    FetchAll;
    BuildIndex(F.BufferIndex);
    Resync([rmCenter]);
    end;
  FPacketRecords:=-1;
end;

procedure TCustomBufDataset.SetIndexName(const AValue: String);

var
  F : TBufDatasetIndex;
  B : TDoubleLinkedBufIndex;
  N : String;

begin
  N:=AValue;
  If (N='') then
    N:=SDefaultIndex;
  F:=FIndexes.FindIndex(N);
  if (F=Nil) and (AValue<>'') and not (csLoading in ComponentState) then
    DatabaseErrorFmt(SIndexNotFound,[AValue],Self);
  if Assigned(F) and Active and not Assigned(F.BufferIndex) then
    CreateIndexWhileActive(F);
  FIndexName:=AValue;
  if Assigned(F) then
    begin
    B:=F.BufferIndex as TDoubleLinkedBufIndex;
    if Assigned(CurrentIndexBuf) then
      B.FCurrentRecBuf:=(CurrentIndexBuf as TDoubleLinkedBufIndex).FCurrentRecBuf;
    FCurrentIndexDef:=F;
    if Active then
      Resync([rmCenter]);
    end
  else
    FCurrentIndexDef:=Nil;
end;

procedure TCustomBufDataset.SetMaxIndexesCount(const AValue: Integer);
begin
  CheckInactive;
  if AValue > 1 then
    FMaxIndexesCount:=AValue
  else
    DatabaseError(SMinIndexes,Self);
end;

procedure TCustomBufDataset.InternalSetToRecord(Buffer: TRecordBuffer);
begin
  CurrentIndexBuf.GotoBookmark(PBufBookmark(Buffer+FRecordSize));
end;

procedure TCustomBufDataset.SetBookmarkData(Buffer: TRecordBuffer; Data: Pointer);
begin
  PBufBookmark(Buffer + FRecordSize)^ := PBufBookmark(Data)^;
end;

procedure TCustomBufDataset.SetBookmarkFlag(Buffer: TRecordBuffer; Value: TBookmarkFlag);
begin
  PBufBookmark(Buffer + FRecordSize)^.BookmarkFlag := Value;
end;

procedure TCustomBufDataset.GetBookmarkData(Buffer: TRecordBuffer; Data: Pointer);
begin
  PBufBookmark(Data)^ := PBufBookmark(Buffer + FRecordSize)^;
  PBufBookmark(Data)^.BookmarkGen := FRecordGeneration;
end;

function TCustomBufDataset.GetBookmarkFlag(Buffer: TRecordBuffer): TBookmarkFlag;
begin
  Result := PBufBookmark(Buffer + FRecordSize)^.BookmarkFlag;
end;

procedure TCustomBufDataset.InternalGotoBookmark(ABookmark: Pointer);
begin
  // note that ABookMark should be a PBufBookmark. But this way it can also be
  // a pointer to a TBufRecLinkItem
  CurrentIndexBuf.GotoBookmark(ABookmark);
end;

function TCustomBufDataset.getnextpacket : integer;

var i : integer;
    pb : TRecordBuffer;
    T : TBufIndex;

begin
  if FAllPacketsFetched then
    begin
    result := 0;
    exit;
    end;
  T:=CurrentIndexBuf;
  T.BeginUpdate;

  i := 0;
  pb := DefaultBufferIndex.SpareBuffer;
  while ((i < FPacketRecords) or (FPacketRecords = -1)) and (LoadBuffer(pb) = grOk) do
    begin
    with DefaultBufferIndex do
      begin
      AddRecord;
      pb := SpareBuffer;
      end;
    inc(i);
    end;

  T.EndUpdate;
  FBRecordCount := FBRecordCount + i;
  if i > 0 then
    FFilteredStale := True;
  result := i;
end;

function TCustomBufDataset.GetFieldSize(FieldDef : TFieldDef) : longint;

begin
  case FieldDef.DataType of
    ftUnknown    : result := 0;
    ftGuid: result := FieldDef.Size + 1;
    ftString,
      ftFixedChar: result := FieldDef.Size*FieldDef.CharSize + 1;
    ftFixedWideChar,
      ftWideString:result := (FieldDef.Size + 1)*FieldDef.CharSize;
    ftShortint,
      ftByte,
      ftSmallint,
      ftWord,
      ftInteger,
      ftAutoInc  : result := sizeof(longint);
    ftBoolean    : result := sizeof(wordbool);
    ftBCD        : result := sizeof(currency);
    ftFmtBCD     : result := sizeof(TBCD);
    ftFloat,
      ftCurrency : result := sizeof(double);
    ftLargeInt   : result := sizeof(largeint);
    ftLongWord   : result := sizeof(longword);
    ftTime,
      ftDate,
      ftDateTime : result := sizeof(TDateTime);
    ftBytes      : result := FieldDef.Size;
    ftVarBytes   : result := FieldDef.Size + 2;
    ftVariant    : result := sizeof(variant);
    ftBlob,
      ftMemo,
      ftGraphic,
      ftFmtMemo,
      ftParadoxOle,
      ftDBaseOle,
      ftTypedBinary,
      ftOraBlob,
      ftOraClob,
      ftWideMemo,
      ftDataSet  : result := sizeof(TBufBlobField);
    ftExtended   : Result := sizeof(Extended);
    ftSingle     : Result := sizeof(Single);
    ftTimeStamp,
      ftOraTimeStamp : Result := sizeof(TSQLTimeStamp);
    ftTimeStampOffset : Result := sizeof(TSQLTimeStampOffset);
    ftADT,
      ftArray    : Result := GetObjectFieldSize(FieldDef);
  else
    DatabaseErrorFmt(SUnsupportedFieldType,[FieldTypeNames[FieldDef.DataType]]);
  end;
{$IFDEF FPC_REQUIRES_PROPER_ALIGNMENT}
  result:=Align(result,4);
{$ENDIF}
end;

function TCustomBufDataset.GetObjectFieldSize(FieldDef: TFieldDef): longint;

const
  NoChildTypes = [ftBlob, ftMemo, ftGraphic, ftFmtMemo, ftParadoxOle, ftDBaseOle, ftTypedBinary,
                  ftOraBlob, ftOraClob, ftWideMemo, ftVariant, ftDataSet, ftReference];

var
  i: Integer;
  lChild: TFieldDef;

begin
  if not FieldDef.HasChildDefs then
    DatabaseErrorFmt(SErrNoChildFieldDefs,[FieldDef.Name],Self);
  Result:=0;
  for i:=0 to FieldDef.ChildDefs.Count-1 do
    begin
    lChild:=FieldDef.ChildDefs[i];
    if lChild.DataType in NoChildTypes then
      DatabaseErrorFmt(SErrUnsupportedChildFieldType,[FieldTypeNames[lChild.DataType],FieldDef.Name],Self);
    if FieldDef.DataType=ftArray then
      begin
      Result:=FieldDef.Size*(1+GetFieldSize(lChild));
      Exit;
      end;
    Inc(Result,1+GetFieldSize(lChild));
    end;
end;

function TCustomBufDataset.GetRecordUpdateBuffer(const ABookmark : TBufBookmark; IncludePrior : boolean = false; AFindNext : boolean = false): boolean;

var x        : integer;
    StartBuf : integer;

begin
  if AFindNext then
    StartBuf := FCurrentUpdateBuffer + 1
  else
    StartBuf := 0;
  Result := False;
  for x := StartBuf to high(FUpdateBuffer) do
   if CurrentIndexBuf.SameBookmarks(@FUpdateBuffer[x].BookmarkData,@ABookmark) or
      (IncludePrior and (FUpdateBuffer[x].UpdateKind=ukDelete) and CurrentIndexBuf.SameBookmarks(@FUpdateBuffer[x].NextBookmarkData,@ABookmark)) then
    begin
    FCurrentUpdateBuffer := x;
    Result := True;
    break;
    end;
end;

function TCustomBufDataset.GetRecordUpdateBufferCached(const ABookmark: TBufBookmark;
  IncludePrior: boolean): boolean;
begin
  // if the current update buffer matches, immediately return true
  if (FCurrentUpdateBuffer < length(FUpdateBuffer)) and (
      CurrentIndexBuf.SameBookmarks(@FUpdateBuffer[FCurrentUpdateBuffer].BookmarkData,@ABookmark) or
      (IncludePrior
        and (FUpdateBuffer[FCurrentUpdateBuffer].UpdateKind=ukDelete)
        and  CurrentIndexBuf.SameBookmarks(@FUpdateBuffer[FCurrentUpdateBuffer].NextBookmarkData,@ABookmark))) then
     begin
     Result := True;
     end
  else
    Result := GetRecordUpdateBuffer(ABookmark,IncludePrior);
end;

function TCustomBufDataset.LoadBuffer(Buffer : TRecordBuffer): TGetResult;

var NullMask        : pbyte;
    x               : longint;
    CreateBlobField : boolean;
    BufBlob         : PBufBlobField;
    lRecord         : TRecordBuffer;

begin
  if not Fetch then
    begin
    Result := grEOF;
    FAllPacketsFetched := True;
    // This code has to be placed elsewhere. At least it should also run when
    // the datapacket is loaded from file ... see IntLoadRecordsFromFile
    BuildIndexes;
    Exit;
    end;

  lRecord := Buffer;
  NullMask := pointer(buffer);
  fillchar(Nullmask^,FNullmaskSize,0);
  inc(buffer,FNullmaskSize);

  for x := 0 to FieldDefs.Count-1 do
    begin
    if FieldDefs[x].HasChildDefs then
      FillChar(buffer^,GetFieldSize(FieldDefs[x]),0);
    if FieldDefs[x].InternalCalcField then
      SetFieldIsNull(NullMask,x)
    else if not LoadField(FieldDefs[x],buffer,CreateBlobField) then
      SetFieldIsNull(NullMask,x)
    else if CreateBlobField then
      begin
      BufBlob := PBufBlobField(Buffer);
      BufBlob^.BlobBuffer := GetNewBlobBuffer;
      LoadBlobIntoBuffer(FieldDefs[x],BufBlob);
      end;
    inc(buffer,GetFieldSize(FieldDefs[x]));
    end;
  if InternalCalcFields then
    RefreshInternalCalcFields(lRecord);
  Result := grOK;
end;

function TCustomBufDataset.GetCurrentBuffer: TRecordBuffer;
begin
  case State of
    dsFilter:        Result := FFilterBuffer;
    dsCalcFields,
      dsInternalCalc: Result := CalcBuffer;
    dsRefreshFields: Result := CurrentIndexBuf.CurrentBuffer
    else             Result := ActiveBuffer;
  end;
end;


function TCustomBufDataset.GetFieldData(Field: TField; Buffer: Pointer;
  NativeFormat: Boolean): Boolean;
begin
  Result := GetFieldData(Field, Buffer);
end;

function TCustomBufDataset.GetFieldData(Field: TField; Buffer: Pointer): Boolean;

var
  CurrBuff : TRecordBuffer;
  lActiveBM, lCursorBM : TBufBookmark;

begin
  Result := False;
  if State = dsOldValue then
  begin
    if FSavedState = dsInsert then
      CurrBuff := nil // old values = null
    else if GetActiveRecordUpdateBuffer then
      CurrBuff := FUpdateBuffer[FCurrentUpdateBuffer].OldValuesBuffer
    else
      begin
      // There is no UpdateBuffer for ActiveRecord, so there are no explicit old values available
      // then we can assume, that old values = current values
      CurrBuff := CurrentIndexBuf.CurrentBuffer;
      if FSavedState in [dsBrowse, dsEdit] then
        begin
        FillChar(lCursorBM, SizeOf(lCursorBM), 0);
        GetBookmarkData(ActiveBuffer, @lActiveBM);
        CurrentIndexBuf.StoreCurrentRecIntoBookmark(@lCursorBM);
        // ActiveRecord points to a record other than the cursor record
        if Assigned(lCursorBM.BookmarkData) and (lActiveBM.BookmarkData <> lCursorBM.BookmarkData) then
          CurrBuff := ActiveBuffer;
        end;
      end;
  end
  else
    CurrBuff := GetCurrentBuffer;

  if not assigned(CurrBuff) then Exit; //Null value

  if (Field.FieldDefListIndex >= 0) and (Field.FieldNo > 0) then
    begin
    inc(CurrBuff,FChildPositions[Field.FieldDefListIndex]);
    if PByte(CurrBuff)^ = 0 then
      Exit;
    if assigned(Buffer) then
      Move((CurrBuff+1)^, Buffer^, Field.DataSize);
    Result := True;
    end
  else If Field.FieldNo > 0 then // If =-1, then calculated/lookup field or =0 unbound field
    begin
    if GetFieldIsNull(pbyte(CurrBuff),Field.FieldNo-1) then
      Exit;
    if assigned(Buffer) then
      begin
      inc(CurrBuff,FFieldBufPositions[Field.FieldNo-1]);
      if Field.DataType=ftVariant then
        begin
        if Assigned(PPointer(CurrBuff)^) then
          PVariant(Buffer)^ := PVariant(PPointer(CurrBuff)^)^
        else
          PVariant(Buffer)^ := Null;
        end
      else if Field.IsBlob or (Field.DataType=ftDataSet) then // we need GetFieldSize for BLOB but Field.DataSize for others - #36747
        Move(CurrBuff^, Buffer^, GetFieldSize(FieldDefs[Field.FieldNo-1]))
      else
        Move(CurrBuff^, Buffer^, Field.DataSize);
      end;
    Result := True;
    end
  else if State <> dsInternalCalc then
    begin
    Inc(CurrBuff, GetRecordSize + Field.Offset);
    Result := Boolean(CurrBuff^);
    if Result and assigned(Buffer) then
      begin
      inc(CurrBuff);
      Move(CurrBuff^, Buffer^, Field.DataSize);
      end;
    end;
end;

procedure TCustomBufDataset.SetFieldData(Field: TField; Buffer: Pointer;
  NativeFormat: Boolean);
begin
  SetFieldData(Field,Buffer);
end;

procedure TCustomBufDataset.SetFieldData(Field: TField; Buffer: Pointer);

var CurrBuff : pointer;
    NullMask : pbyte;

begin
  if not (State in dsWriteModes) then
    DatabaseErrorFmt(SNotEditing, [Name], Self);
  CurrBuff := GetCurrentBuffer;
  If Field.FieldNo > 0 then // If =-1, then calculated/lookup field or =0 unbound field
    begin
    if Field.ReadOnly and not (State in [dsSetKey, dsFilter, dsRefreshFields, dsInternalCalc]) then
      DatabaseErrorFmt(SReadOnlyField, [Field.DisplayName]);
    if State in [dsEdit, dsInsert, dsNewValue] then
      Field.Validate(Buffer);
    NullMask := CurrBuff;

    if Field.FieldDefListIndex >= 0 then
      begin
      inc(CurrBuff,FChildPositions[Field.FieldDefListIndex]);
      if assigned(buffer) then
        begin
        Move(Buffer^, (CurrBuff+1)^, Field.DataSize);
        PByte(CurrBuff)^ := 1;
        unSetFieldIsNull(NullMask,Field.FieldNo-1);
        end
      else
        PByte(CurrBuff)^ := 0;
      end
    else
      begin
      inc(CurrBuff,FFieldBufPositions[Field.FieldNo-1]);
      if assigned(buffer) then
        begin
        if Field.DataType=ftVariant then
          PPointer(CurrBuff)^ := NewVariantBuffer(PVariant(Buffer)^)
        else if Field.IsBlob or (Field.DataType=ftDataSet) then // we need GetFieldSize for BLOB but Field.DataSize for others - #36747
          Move(Buffer^, CurrBuff^, GetFieldSize(FieldDefs[Field.FieldNo-1]))
        else
          Move(Buffer^, CurrBuff^, Field.DataSize);
        unSetFieldIsNull(NullMask,Field.FieldNo-1);
        end
      else
        SetFieldIsNull(NullMask,Field.FieldNo-1);
      end;
    end
  else if State = dsInternalCalc then
    Exit
  else
    begin
    Inc(CurrBuff, GetRecordSize + Field.Offset);
    Boolean(CurrBuff^) := Buffer <> nil;
    inc(CurrBuff);
    if assigned(Buffer) then
      Move(Buffer^, CurrBuff^, Field.DataSize);
    end;
  if State = dsRefreshFields then
    InvalidateFilteredRecs;
  if not (State in [dsCalcFields, dsInternalCalc, dsFilter, dsNewValue]) then
    DataEvent(deFieldChange, PtrInt(Field));
end;

procedure TCustomBufDataset.InternalDelete;
var RemRec : pointer;
    RemRecBookmrk : TBufBookmark;
begin
  InternalSetToRecord(ActiveBuffer);
  // Remove the record from all active indexes
  CurrentIndexBuf.StoreCurrentRecIntoBookmark(@RemRecBookmrk);
  RemRec := CurrentIndexBuf.CurrentBuffer;
  RemoveRecordFromIndexes(RemRecBookmrk);

  if not GetActiveRecordUpdateBuffer then
    begin
    FCurrentUpdateBuffer := length(FUpdateBuffer);
    SetLength(FUpdateBuffer,FCurrentUpdateBuffer+1);
    FUpdateBuffer[FCurrentUpdateBuffer].OldValuesBuffer := IntAllocRecordBuffer;
    move(RemRec^, FUpdateBuffer[FCurrentUpdateBuffer].OldValuesBuffer^,FRecordSize);
    end
  else
    begin
    if FUpdateBuffer[FCurrentUpdateBuffer].UpdateKind <> ukModify then
      begin
      FUpdateBuffer[FCurrentUpdateBuffer].OldValuesBuffer := nil;  //this 'disables' the updatebuffer
      // Do NOT release record buffer (pointed to by RemRecBookmrk.BookmarkData) here
      //  - When record is inserted and deleted (and memory released) and again inserted then the same memory block can be returned
      //    which leads to confusion, because we get the same BookmarkData for distinct records
      //  - In CancelUpdates when records are restored, it is expected that deleted records still exist in memory
      // There also could be record(s) in the update buffer that is linked to this record.
      end;
    end;
  CurrentIndexBuf.StoreCurrentRecIntoBookmark(@FUpdateBuffer[FCurrentUpdateBuffer].NextBookmarkData);
  FUpdateBuffer[FCurrentUpdateBuffer].BookmarkData := RemRecBookmrk;
  FUpdateBuffer[FCurrentUpdateBuffer].UpdateKind := ukDelete;
  dec(FBRecordCount);
  InvalidateFilteredRecs;
  if Assigned(DataSetField) then
    StoreNestedRecords;
end;


procedure TCustomBufDataset.ApplyRecUpdate(UpdateKind : TUpdateKind);

begin
  raise EDatabaseError.Create(SApplyRecNotSupported);
end;

procedure TCustomBufDataset.CancelRecordUpdateBuffer(AUpdateBufferIndex: integer; var ABookmark: TBufBookmark);
var
  ARecordBuffer: TRecordBuffer;
  NBookmark    : TBufBookmark;
  i            : integer;
begin
  InvalidateFilteredRecs;
  with FUpdateBuffer[AUpdateBufferIndex] do
    if Assigned(BookmarkData.BookmarkData) then // this is used to exclude buffers which are already handled
      begin
      case UpdateKind of
        ukModify:
          begin
          CurrentIndexBuf.GotoBookmark(@BookmarkData);
          ReleaseSupersededBlobs(TRecordBuffer(CurrentIndexBuf.CurrentBuffer),TRecordBuffer(OldValuesBuffer));
          move(TRecordBuffer(OldValuesBuffer)^, TRecordBuffer(CurrentIndexBuf.CurrentBuffer)^, FRecordSize);
          FreeRecordBuffer(OldValuesBuffer);
          end;
        ukDelete:
          if (assigned(OldValuesBuffer)) then
            begin
            CurrentIndexBuf.GotoBookmark(@NextBookmarkData);
            CurrentIndexBuf.InsertRecordBeforeCurrentRecord(TRecordBuffer(BookmarkData.BookmarkData));
            CurrentIndexBuf.ScrollBackward;
            move(TRecordBuffer(OldValuesBuffer)^, TRecordBuffer(CurrentIndexBuf.CurrentBuffer)^, FRecordSize);
            FreeRecordBuffer(OldValuesBuffer);
            inc(FBRecordCount);
            end;
        ukInsert:
          begin
          CurrentIndexBuf.GotoBookmark(@BookmarkData);
          ARecordBuffer := CurrentIndexBuf.CurrentRecord;

          // Find next record's bookmark
          CurrentIndexBuf.DoScrollForward;
          CurrentIndexBuf.StoreCurrentRecIntoBookmark(@NBookmark);
          // Process (re-link) all update buffers linked to this record before this record is removed
          //  Modified record #1, which is later deleted can be linked to another inserted record #2. In this case deleted record #1 precedes inserted #2 in update buffer.
          //  Deleted records, which are deleted after this record is inserted are in update buffer after this record.
          //  if we need revert inserted record which is linked from another deleted records, then we must re-link these records
          for i:=0 to high(FUpdateBuffer) do
            if (FUpdateBuffer[i].UpdateKind = ukDelete) and
               (FUpdateBuffer[i].NextBookmarkData.BookmarkData = BookmarkData.BookmarkData) then
              FUpdateBuffer[i].NextBookmarkData := NBookmark;

          // ReSync won't work if the CurrentBuffer is freed ... so in this case move to next/prior record
          if CurrentIndexBuf.SameBookmarks(@BookmarkData,@ABookmark) then
            with CurrentIndexBuf do
              begin
              GotoBookmark(@ABookmark);
              if ScrollForward = grEOF then
                if ScrollBackward = grBOF then
                  ScrollLast;  // last record will be removed from index, so move to spare record
              StoreCurrentRecIntoBookmark(@ABookmark);
              end;

          RemoveRecordFromIndexes(BookmarkData);
          ReleaseSupersededBlobs(ARecordBuffer,nil);
          FreeRecordBuffer(ARecordBuffer);
          dec(FBRecordCount);
          end;
      end;
      BookmarkData.BookmarkData := nil;
      end;
end;

procedure TCustomBufDataset.RevertRecord;
var
  ABookmark : TBufBookmark;
begin
  CheckBrowseMode;

  if GetActiveRecordUpdateBuffer then
  begin
    CurrentIndexBuf.StoreCurrentRecIntoBookmark(@ABookmark);

    CancelRecordUpdateBuffer(FCurrentUpdateBuffer, ABookmark);

    // remove update record of current record from update-buffer array
    Move(FUpdateBuffer[FCurrentUpdateBuffer+1], FUpdateBuffer[FCurrentUpdateBuffer], (High(FUpdateBuffer)-FCurrentUpdateBuffer)*SizeOf(TRecUpdateBuffer));
    SetLength(FUpdateBuffer, High(FUpdateBuffer));

    CurrentIndexBuf.GotoBookmark(@ABookmark);

    if Assigned(DataSetField) then
      StoreNestedRecords;
    Resync([]);
  end;
end;

procedure TCustomBufDataset.CancelUpdates;
var
  ABookmark : TBufBookmark;
  r         : Integer;
begin
  CheckBrowseMode;

  if Length(FUpdateBuffer) > 0 then
    begin
    CurrentIndexBuf.StoreCurrentRecIntoBookmark(@ABookmark);

    for r := High(FUpdateBuffer) downto 0 do
      CancelRecordUpdateBuffer(r, ABookmark);
    SetLength(FUpdateBuffer, 0);

    CurrentIndexBuf.GotoBookmark(@ABookmark);

    if Assigned(DataSetField) then
      StoreNestedRecords;
    Resync([]);
    end;
end;

procedure TCustomBufDataset.SetOnUpdateError(const AValue: TResolverErrorEvent);

begin
  FOnUpdateError := AValue;
end;


function TCustomBufDataset.ApplyRecUpdateEx(UpdateKind: TUpdateKind): TApplyRecUpdateResult;

begin
  Result:=Default(TApplyRecUpdateResult);
  Result.Async:=False;
  Result.Response:=rrApply;
  ApplyRecUpdate(UpdateKind);
end;

Function TCustomBufDataset.HandleUpdateError(aUpdate : TRecUpdateBuffer; var aResult : TApplyRecUpdateResult; E : Exception) : Boolean;

Var
  AUpdateError : EUpdateError;

begin
  Result:=False;
  AUpdateError := PSGetUpdateException(Exception(AcquireExceptionObject), nil);
  if assigned(FOnUpdateError) then
    begin
    FOnUpdateError(Self, Self, AUpdateError, aUpdate.UpdateKind, aResult.Response);
    AUpdateError.Free;
    Result:=aResult.Response=rrApply;
    end
  else if (aResult.Response = rrAbort) then
    begin
    raise AUpdateError;
    end
  else
    aUpdateError.Free;
end;

Procedure TCustomBufDataset.PrepareForUpdate(aUpdate : TRecUpdateBuffer);

begin
  // For async, this could be a different buffer than the buffer
  CurrentIndexBuf.GotoBookmark(@aUpdate.BookmarkData);
  // Synchronise the CurrentBuffer to the ActiveBuffer
  CurrentRecordToBuffer(ActiveBuffer);
end;

function TCustomBufDataset.DoApplyUpdate(var aUpdate : TRecUpdateBuffer; AbortOnError : Boolean): TApplyRecUpdateResult;

Const
  ErrorResponse : Array[Boolean] of TResolverResponse = (rrSkip,rrAbort);

begin
  Result.Async:=False;
  Result.Response:=rrApply;
  Result.HadError:=False;
  // If the record is first inserted and afterwards deleted, do nothing
  if ((aUpdate.UpdateKind=ukDelete) and not (assigned(aUpdate.OldValuesBuffer))) then
    exit;
  try
     PrepareForUpdate(aUpdate);
     Result:=ApplyRecUpdateEx(aUpdate.UpdateKind);
  except
    on E: EDatabaseError do
      begin
      Result.Response:=ErrorResponse[AbortOnError];
      Result.HadError:=True;
      if HandleUpdateError(aUpdate,Result,E) then
        DoApplyUpdate(aUpdate,AbortOnError)
      else
        raise;
      end;
  end;
end;

procedure TCustomBufDataset.ResolvedRecord(Var aUpdate : TRecUpdateBuffer);

begin
  FreeRecordBuffer(aUpdate.OldValuesBuffer);
  if aUpdate.UpdateKind = ukDelete then
    FreeRecordBuffer(TRecordBuffer(AUpdate.BookmarkData.BookmarkData));
  AUpdate.BookmarkData.BookmarkData := nil;
  aUpdate.Processing:=False;
end;

procedure TCustomBufDataset.ApplyUpdates(MaxErrors: Integer);

var r            : Integer;
    FailedCount  : integer;
    Res : TApplyRecUpdateResult;
    StoreCurrRec : TBufBookmark;
    aSyncDetected : Boolean;
    aOldState : TDataSetState;
    UpdOK : Boolean;

begin
  if Assigned(DataSetField) then
    DatabaseError(SErrNestedApplyUpdates,Self);
  Res:=Default(TApplyRecUpdateResult);
  Res.Response:=rrApply;
  CheckBrowseMode;
  InvalidateFilteredRecs;
  CurrentIndexBuf.StoreCurrentRecIntoBookmark(@StoreCurrRec);
  aSyncDetected:=False;
  aOldState:=SetTempState(dsBlockRead);
  try
    DisableControls;
    r := 0;
    FailedCount := 0;
    while (r < Length(FUpdateBuffer)) and (Res.Response <> rrAbort) do
      // S
      if Not FUpdateBuffer[r].Processing then
        begin
        UpdOK:=False;
        FUpdateBuffer[r].Processing:=True;
        try
          Res:=DoApplyUpdate(FUpdateBuffer[r],FailedCount>=MaxErrors);
          UpdOK:=True;
        finally
          if Res.Async then
            aSyncDetected:=True
          else
            begin
            FUpdateBuffer[r].Processing:=False;
            if not UpdOK then // We have an exception, res is not valid in this case. So force HadError
              begin
              Res.HadError:=True;
              Res.Response:=rrAbort;
              end;
            if Res.HadError then
              Inc(FailedCount);
            if Res.Response in [rrApply, rrIgnore] then
              ResolvedRecord(FUpdateBuffer[r]);
            end;
        end;
        inc(r);
        end;
  finally
    try
      if (FailedCount=0) and Not (AsyncDetected or ManualMergeChangeLog) then
        MergeChangeLog;
      InternalGotoBookmark(@StoreCurrRec);
      Resync([]);
    finally
      RestoreState(aOldState);
      EnableControls;
    end;
  end;
end;

procedure TCustomBufDataset.ApplyUpdates; // For backward compatibility

begin
  ApplyUpdates(0);
end;

procedure TCustomBufDataset.MergeChangeLog;

var
  r,aCount : Integer;

begin
  aCount:=0;
  for r:=0 to length(FUpdateBuffer)-1 do
    if FUpdateBuffer[r].Processing then
      Inc(aCount);
  If aCount>0 then
    Raise EDatabaseError.CreateFmt(SErrUpdatesInProgess,[ACount]);
  for r:=0 to length(FUpdateBuffer)-1 do
    if assigned(FUpdateBuffer[r].OldValuesBuffer) then
      FreeMem(FUpdateBuffer[r].OldValuesBuffer);
  SetLength(FUpdateBuffer,0);
  if assigned(FUpdateBlobBuffers) then for r:=0 to length(FUpdateBlobBuffers)-1 do
    if assigned(FUpdateBlobBuffers[r]) then
      begin
      // update blob buffer is already referenced from record buffer (see InternalPost)
      if FUpdateBlobBuffers[r]^.OrgBufID >= 0 then
        begin
        FreeBlobBuffer(FBlobBuffers[FUpdateBlobBuffers[r]^.OrgBufID]);
        FBlobBuffers[FUpdateBlobBuffers[r]^.OrgBufID] := FUpdateBlobBuffers[r];
        end
      else
        begin
        setlength(FBlobBuffers,length(FBlobBuffers)+1);
        FUpdateBlobBuffers[r]^.OrgBufID := high(FBlobBuffers);
        FBlobBuffers[high(FBlobBuffers)] := FUpdateBlobBuffers[r];
        end;
      end;
  SetLength(FUpdateBlobBuffers,0);
end;


procedure TCustomBufDataset.InternalCancel;

Var i            : integer;

begin
  if assigned(FUpdateBlobBuffers) then for i:=0 to high(FUpdateBlobBuffers) do
    if assigned(FUpdateBlobBuffers[i]) and (FUpdateBlobBuffers[i]^.FieldNo>0) then
      FreeBlobBuffer(FUpdateBlobBuffers[i]);
end;

procedure TCustomBufDataset.InternalPost;

Var ABuff        : TRecordBuffer;
    i            : integer;
    ABookmark    : PBufBookmark;

begin
  inherited InternalPost;

  if assigned(FUpdateBlobBuffers) then for i:=0 to high(FUpdateBlobBuffers) do
   if assigned(FUpdateBlobBuffers[i]) and (FUpdateBlobBuffers[i]^.FieldNo>0) then
    FUpdateBlobBuffers[i]^.FieldNo := -1;

  InvalidateFilteredRecs;
  if State = dsInsert then
    begin
    if assigned(FAutoIncField) then
      begin
      FAutoIncField.AsInteger := FAutoIncValue;
      inc(FAutoIncValue);
      end;
    // The active buffer is the newly created TDataSet record,
    // from which the bookmark is set to the record where the new record should be
    // inserted
    ABookmark := PBufBookmark(ActiveBuffer + FRecordSize);
    // Create the new record buffer
    ABuff := IntAllocRecordBuffer;

    // Add new record to all active indexes
    for i := 0 to FIndexes.Count-1 do
      if BufIndexdefs[i].IsActiveIndex(FCurrentIndexDef) then
      begin
        if ABookmark^.BookmarkFlag = bfEOF then
          // append at end
          BufIndexes[i].ScrollLast
        else
          // insert (before current record)
          BufIndexes[i].GotoBookmark(ABookmark);

        // insert new record before current record
        BufIndexes[i].InsertRecordBeforeCurrentRecord(ABuff);
        // newly inserted record becomes current record
        BufIndexes[i].ScrollBackward;
      end;

    // Link the newly created record buffer to the newly created TDataSet record
    CurrentIndexBuf.StoreCurrentRecIntoBookmark(ABookmark);
    ABookmark^.BookmarkFlag := bfInserted;

    inc(FBRecordCount);
    end
  else
    InternalSetToRecord(ActiveBuffer);

  // If there is no updatebuffer already, add one
  if not GetActiveRecordUpdateBuffer then
    begin
    // Add a new updatebuffer
    FCurrentUpdateBuffer := length(FUpdateBuffer);
    SetLength(FUpdateBuffer,FCurrentUpdateBuffer+1);

    // Store a bookmark of the current record into the updatebuffer's bookmark
    CurrentIndexBuf.StoreCurrentRecIntoBookmark(@FUpdateBuffer[FCurrentUpdateBuffer].BookmarkData);

    if State = dsEdit then
      begin
      // Create an OldValues buffer with the old values of the record
      FUpdateBuffer[FCurrentUpdateBuffer].UpdateKind := ukModify;
      FUpdateBuffer[FCurrentUpdateBuffer].OldValuesBuffer := IntAllocRecordBuffer;
      // Move only the real data
      move(CurrentIndexBuf.CurrentBuffer^, FUpdateBuffer[FCurrentUpdateBuffer].OldValuesBuffer^, FRecordSize);
      end
    else
      begin
      FUpdateBuffer[FCurrentUpdateBuffer].UpdateKind := ukInsert;
      FUpdateBuffer[FCurrentUpdateBuffer].OldValuesBuffer := nil;
      end;
    end;

  if InternalCalcFields then
    RefreshInternalCalcFields(ActiveBuffer);
  Move(ActiveBuffer^, CurrentIndexBuf.CurrentBuffer^, FRecordSize);

  // new data are now in current record so reorder current record if needed
  for i := 0 to FIndexes.Count-1 do
    if BufIndexDefs[i].MustBuild(FCurrentIndexDef) then
      BufIndexes[i].OrderCurrentRecord;
  if Assigned(DataSetField) then
    StoreNestedRecords;
end;

procedure TCustomBufDataset.CalcRecordSize;

var x : longint;
    lIndex : Integer;
    lHasChildDefs : Boolean;

begin
  FNullmaskSize := (FieldDefs.Count+7) div 8;
{$IFDEF FPC_REQUIRES_PROPER_ALIGNMENT}
  FNullmaskSize:=Align(FNullmaskSize,4);
{$ENDIF}
  FRecordSize := FNullmaskSize;
  SetLength(FFieldBufPositions,FieldDefs.count);
  for x := 0 to FieldDefs.count-1 do
    begin
    FFieldBufPositions[x] := FRecordSize;
    inc(FRecordSize, GetFieldSize(FieldDefs[x]));
    end;
  SetLength(FChildPositions,0);
  lHasChildDefs:=False;
  for x := 0 to FieldDefs.count-1 do
    lHasChildDefs:=lHasChildDefs or (FieldDefs[x].HasChildDefs and (FieldDefs[x].DataType<>ftDataSet));
  SetLength(FNestedAutoIncValues,FieldDefs.Count);
  for x := 0 to FieldDefs.Count-1 do
    if FNestedAutoIncValues[x]<1 then
      FNestedAutoIncValues[x]:=1;
  if lHasChildDefs then
    begin
    SetLength(FChildPositions,FieldDefList.Count);
    lIndex:=0;
    CalcChildPositions(FieldDefs,0,True,lIndex);
    if lIndex<>FieldDefList.Count then
      DatabaseError(SErrFieldDefListMismatch,Self);
    end;
end;

procedure TCustomBufDataset.CalcChildPositions(aDefs: TFieldDefs; aBase: Longint; aTop: Boolean; var aIndex: Integer);

var
  i, j, lPos, lValue, lSlot: Longint;
  lDef, lElement: TFieldDef;

begin
  lPos:=aBase;
  for i:=0 to aDefs.Count-1 do
    begin
    lDef:=aDefs[i];
    if aTop then
      begin
      FChildPositions[aIndex]:=-1;
      lValue:=FFieldBufPositions[i];
      end
    else
      begin
      FChildPositions[aIndex]:=lPos;
      lValue:=lPos+1;
      end;
    Inc(aIndex);
    if lDef.HasChildDefs and (lDef.DataType<>ftDataSet) then
      if lDef.DataType=ftArray then
        begin
        lElement:=lDef.ChildDefs[0];
        lSlot:=1+GetFieldSize(lElement);
        for j:=0 to lDef.Size-1 do
          begin
          FChildPositions[aIndex]:=lValue+j*lSlot;
          Inc(aIndex);
          if (lElement.DataType=ftADT) and lElement.HasChildDefs then
            CalcChildPositions(lElement.ChildDefs,lValue+j*lSlot+1,False,aIndex);
          end;
        end
      else
        CalcChildPositions(lDef.ChildDefs,lValue,False,aIndex);
    if not aTop then
      Inc(lPos,1+GetFieldSize(lDef));
    end;
end;

function TCustomBufDataset.GetIndexFieldNames: String;

var
  i, p: integer;
  s: string;
  IndexBuf: TBufIndex;

begin
  Result := FIndexFieldNames;
  IndexBuf:=CurrentIndexBuf;
  if (IndexBuf=Nil) then
    Exit;
  Result:='';
  for i := 1 to WordCount(IndexBuf.FieldsName, [Limiter]) do
  begin
    s := ExtractDelimited(i, IndexBuf.FieldsName, [Limiter]);
    p := Pos(s, IndexBuf.DescFields);
    if p>0 then
      s := s + Desc;
    Result := Result + Limiter + s;
  end;
  if (Length(Result)>0) and (Result[1]=Limiter) then
    system.Delete(Result, 1, 1);
end;

function TCustomBufDataset.GetIndexName: String;
begin
  if (FIndexes.Count>0) and (CurrentIndexBuf <> nil) then
    result := CurrentIndexBuf.Name
  else
    result := FIndexName;
end;

function TCustomBufDataset.GetBufUniDirectional: boolean;
begin
  result := IsUniDirectional;
end;

function TCustomBufDataset.GetPacketReader(const Format: TDataPacketFormat; const AStream: TStream): TDataPacketReader;

var
  APacketReader: TDataPacketReader;
  APacketReaderReg: TDatapacketReaderRegistration;
  Fmt : TDataPacketFormat;
begin
  fmt:=Format;
  if (Fmt=dfDefault) then
    fmt:=DefaultReadFileFormat;
  if fmt=dfDefault then
    APacketReader := CreateDefaultPacketReader(AStream)
  else if GetRegisterDatapacketReader(AStream, fmt, APacketReaderReg) then
    APacketReader := APacketReaderReg.ReaderClass.Create(Self, AStream)
  else if TFpcBinaryDatapacketHandler.RecognizeStream(AStream) then
    begin
    AStream.Seek(0, soFromBeginning);
    APacketReader := TFpcBinaryDatapacketHandler.Create(Self, AStream)
    end
  else
    DatabaseError(SStreamNotRecognised,Self);
  Result:=APacketReader;
end;

function TCustomBufDataset.GetRecordSize : Word;

begin
  result := FRecordSize + BookmarkSize;
end;

function TCustomBufDataset.GetChangeCount: integer;

begin
  result := length(FUpdateBuffer);
end;


procedure TCustomBufDataset.InternalInitRecord(Buffer:  TRecordBuffer);

begin
  FillChar(Buffer^, FRecordSize, #0);

  fillchar(Buffer^,FNullmaskSize,255);
end;

procedure TCustomBufDataset.SetRecNo(Value: Longint);

var ABookmark : TBufBookmark;

begin
  CheckBrowseMode;
  if FilterRestricts then
    begin
    UpdateFilteredRecs;
    while (Value > FFilteredCount) and (getnextpacket > 0) do
      UpdateFilteredRecs;
    if (Value > FFilteredCount) or (Value < 1) then
      begin
      DatabaseError(SNoSuchRecord, Self);
      exit;
      end;
    ABookmark := Default(TBufBookmark);
    ABookmark.BookmarkData := FFilteredRecs[Value-1];
    CurrentIndexBuf.GotoBookmark(@ABookmark);
    end
  else
    begin
    if Value > FBRecordCount then
      repeat until (getnextpacket < FPacketRecords) or (Value <= FBRecordCount) or (FPacketRecords = -1);

    if (Value > FBRecordCount) or (Value < 1) then
      begin
      DatabaseError(SNoSuchRecord, Self);
      exit;
      end;

    CurrentIndexBuf.RecNo:=Value;
    end;
  CurrentIndexBuf.StoreCurrentRecIntoBookmark(@ABookmark);
  GotoBookmark(@ABookmark);
end;

function TCustomBufDataset.GetRecNo: Longint;

var
  lBookmark, lSavedPos : TBufBookmark;
  lInCalc : Boolean;

begin
  lInCalc := State in [dsCalcFields, dsInternalCalc];
  if IsUniDirectional then
    Result := -1
  else if (FBRecordCount = 0) or (State = dsInsert) then
    Result := 0
  else if lInCalc and (GetBookmarkFlag(CalcBuffer) <> bfCurrent) then
    Result := 0
  else
    begin
    // Calc state: number of the record in CalcBuffer; calc and filter state leave the cursor where the fetch put it.
    if lInCalc then
      begin
      CurrentIndexBuf.StoreCurrentRecIntoBookmark(@lSavedPos);
      CurrentIndexBuf.GotoBookmark(PBufBookmark(CalcBuffer + FRecordSize));
      end
    else if State <> dsFilter then
      UpdateCursorPos;
    try
      if FilterRestricts then
        begin
        UpdateFilteredRecs;
        CurrentIndexBuf.StoreCurrentRecIntoBookmark(@lBookmark);
        Result := FilteredRecNo(lBookmark.BookmarkData);
        end
      else
        Result := CurrentIndexBuf.RecNo;
    finally
      if lInCalc then
        CurrentIndexBuf.GotoBookmark(@lSavedPos);
    end;
    end;
end;

function TCustomBufDataset.IsCursorOpen: Boolean;

begin
  Result := FOpen;
end;

function TCustomBufDataset.GetRecordCount: Longint;
begin
  if not Active then
    Result:=0
  else if FilterRestricts then
    begin
    FetchAll;
    UpdateFilteredRecs;
    Result:=FFilteredCount;
    end
  else
    Result := FBRecordCount;
end;

function TCustomBufDataset.FilterRestricts: Boolean;

begin
  Result:=Filtered and ((Filter<>'') or Assigned(OnFilterRecord))
          and not IsUniDirectional and not FFilteredScanning;
end;


procedure TCustomBufDataset.InvalidateFilteredRecs;

begin
  FFilteredValid:=False;
  FFilteredPositionCount:=-1;
end;


procedure TCustomBufDataset.UpdateFilteredRecs;

begin
  if FFilteredValid and (FFilteredIndex<>CurrentIndexBuf) then
    InvalidateFilteredRecs;
  if FFilteredValid and FFilteredStale and (FFilteredIndex<>DefaultBufferIndex) then
    InvalidateFilteredRecs;
  if not FFilteredValid then
    begin
    FFilteredCount:=0;
    FFilteredPositionCount:=-1;
    FFilteredLastRec:=nil;
    FFilteredIndex:=CurrentIndexBuf;
    FFilteredStale:=False;
    ScanFilteredRecs(nil);
    end
  else if FFilteredStale then
    begin
    FFilteredStale:=False;
    ScanFilteredRecs(FFilteredLastRec);
    end;
end;


procedure TCustomBufDataset.ScanFilteredRecs(aFromRec: PBufRecLinkItem);

var
  lSaved, lWalk: TBufBookmark;
  lBuffer, lSavedFilterBuffer: TRecordBuffer;
  lSavedState: TDataSetState;
  lAcceptable: Boolean;
  lResult: TGetResult;

begin
  lBuffer:=AllocRecordBuffer;
  lSavedFilterBuffer:=FFilterBuffer;
  CurrentIndexBuf.StoreCurrentRecIntoBookmark(@lSaved);
  FFilteredScanning:=True;
  try
    try
      if aFromRec=nil then
        lResult:=CurrentIndexBuf.ScrollFirst
      else
        begin
        lWalk:=Default(TBufBookmark);
        lWalk.BookmarkData:=aFromRec;
        CurrentIndexBuf.GotoBookmark(@lWalk);
        lResult:=CurrentIndexBuf.ScrollForward;
        end;
      while lResult=grOK do
        begin
        CurrentRecordToBuffer(lBuffer);
        CurrentIndexBuf.StoreCurrentRecIntoBookmark(@lWalk);
        FFilterBuffer:=lBuffer;
        lSavedState:=SetTempState(dsFilter);
        try
          DoFilterRecord(lAcceptable);
        finally
          RestoreState(lSavedState);
        end;
        if lAcceptable then
          begin
          if FFilteredCount=Length(FFilteredRecs) then
            SetLength(FFilteredRecs,2*FFilteredCount+16);
          FFilteredRecs[FFilteredCount]:=lWalk.BookmarkData;
          Inc(FFilteredCount);
          end;
        FFilteredLastRec:=lWalk.BookmarkData;
        CurrentIndexBuf.GotoBookmark(@lWalk);
        lResult:=CurrentIndexBuf.ScrollForward;
        end;
      FFilteredValid:=True;
    except
      InvalidateFilteredRecs;
      raise;
    end;
  finally
    FFilteredScanning:=False;
    CurrentIndexBuf.GotoBookmark(@lSaved);
    FFilterBuffer:=lSavedFilterBuffer;
    FreeRecordBuffer(lBuffer);
  end;
end;


// Sorts aPositions[aLow..aHigh] on the record address.
procedure SortRecPositions(var aPositions: TBufRecPositions; aLow, aHigh: Integer);

var
  i, j: Integer;
  lPivot: PtrUInt;
  lSwap: TBufRecPosition;

begin
  while aLow<aHigh do
    begin
    lPivot:=PtrUInt(aPositions[(aLow+aHigh) div 2].Rec);
    i:=aLow;
    j:=aHigh;
    repeat
      while PtrUInt(aPositions[i].Rec)<lPivot do
        Inc(i);
      while PtrUInt(aPositions[j].Rec)>lPivot do
        Dec(j);
      if i<=j then
        begin
        lSwap:=aPositions[i];
        aPositions[i]:=aPositions[j];
        aPositions[j]:=lSwap;
        Inc(i);
        Dec(j);
        end;
    until i>j;
    if (j-aLow)<(aHigh-i) then
      begin
      SortRecPositions(aPositions,aLow,j);
      aLow:=i;
      end
    else
      begin
      SortRecPositions(aPositions,i,aHigh);
      aHigh:=j;
      end;
    end;
end;


function TCustomBufDataset.FilteredRecNo(aRec: PBufRecLinkItem): Integer;

var
  i, lLow, lHigh, lMid: Integer;

begin
  if FFilteredPositionCount<>FFilteredCount then
    begin
    SetLength(FFilteredPositions,FFilteredCount);
    for i:=0 to FFilteredCount-1 do
      begin
      FFilteredPositions[i].Rec:=FFilteredRecs[i];
      FFilteredPositions[i].RecNo:=i+1;
      end;
    SortRecPositions(FFilteredPositions,0,FFilteredCount-1);
    FFilteredPositionCount:=FFilteredCount;
    end;
  Result:=0;
  lLow:=0;
  lHigh:=FFilteredPositionCount-1;
  while lLow<=lHigh do
    begin
    lMid:=(lLow+lHigh) div 2;
    if PtrUInt(FFilteredPositions[lMid].Rec)<PtrUInt(aRec) then
      lLow:=lMid+1
    else if PtrUInt(FFilteredPositions[lMid].Rec)>PtrUInt(aRec) then
      lHigh:=lMid-1
    else
      Exit(FFilteredPositions[lMid].RecNo);
    end;
end;


function TCustomBufDataset.UpdateStatus: TUpdateStatus;

begin
  Result:=usUnmodified;
  if GetActiveRecordUpdateBuffer then
    case FUpdateBuffer[FCurrentUpdateBuffer].UpdateKind of
      ukModify : Result := usModified;
      ukInsert : Result := usInserted;
      ukDelete : Result := usDeleted;
    end;
end;

function TCustomBufDataset.GetNewBlobBuffer : PBlobBuffer;

var ABlobBuffer : PBlobBuffer;

begin
  setlength(FBlobBuffers,length(FBlobBuffers)+1);
  new(ABlobBuffer);
  fillbyte(ABlobBuffer^,sizeof(ABlobBuffer^),0);
  ABlobBuffer^.OrgBufID := high(FBlobBuffers);
  FBlobBuffers[high(FBlobBuffers)] := ABlobBuffer;
  result := ABlobBuffer;
end;

function TCustomBufDataset.GetNewWriteBlobBuffer : PBlobBuffer;

var ABlobBuffer : PBlobBuffer;

begin
  setlength(FUpdateBlobBuffers,length(FUpdateBlobBuffers)+1);
  new(ABlobBuffer);
  fillbyte(ABlobBuffer^,sizeof(ABlobBuffer^),0);
  FUpdateBlobBuffers[high(FUpdateBlobBuffers)] := ABlobBuffer;
  result := ABlobBuffer;
end;

procedure TCustomBufDataset.FreeBlobBuffer(var ABlobBuffer: PBlobBuffer);

begin
  if not Assigned(ABlobBuffer) then Exit;
  FreeMem(ABlobBuffer^.Buffer, ABlobBuffer^.Size);
  Dispose(ABlobBuffer);
  ABlobBuffer := Nil;
end;


procedure TCustomBufDataset.FreeVariantBuffers;

var
  i: Integer;

begin
  for i:=0 to High(FVariantBuffers) do
    Dispose(FVariantBuffers[i]);
  SetLength(FVariantBuffers,0);
end;


function TCustomBufDataset.NewVariantBuffer(const aValue: Variant): PVariant;

begin
  New(Result);
  Result^:=aValue;
  SetLength(FVariantBuffers,Length(FVariantBuffers)+1);
  FVariantBuffers[High(FVariantBuffers)]:=Result;
end;


function TCustomBufDataset.BlobSlot(aBuffer: TRecordBuffer; aFieldNo: Integer): PBufBlobField;

begin
  Result:=PBufBlobField(aBuffer+FFieldBufPositions[aFieldNo]);
end;


procedure TCustomBufDataset.StoreBlobSlot(aBuffer: TRecordBuffer; aFieldNo: Integer; aBlob: PBlobBuffer);

var
  lSlot: PBufBlobField;

begin
  lSlot:=BlobSlot(aBuffer,aFieldNo);
  FillChar(lSlot^,SizeOf(TBufBlobField),0);
  lSlot^.BlobBuffer:=aBlob;
  if Assigned(aBlob) then
    unSetFieldIsNull(PByte(aBuffer),aFieldNo)
  else
    SetFieldIsNull(PByte(aBuffer),aFieldNo);
end;


procedure TCustomBufDataset.ReleaseSupersededBlob(aOld: PBlobBuffer; aKeep: TRecordBuffer; aFieldNo: Integer);

var
  i: Integer;

begin
  if aOld=nil then
    Exit;
  if Assigned(aKeep) and not GetFieldIsNull(PByte(aKeep),aFieldNo) and (BlobSlot(aKeep,aFieldNo)^.BlobBuffer=aOld) then
    Exit;
  for i:=0 to High(FUpdateBlobBuffers) do
    if FUpdateBlobBuffers[i]=aOld then
      begin
      FreeBlobBuffer(FUpdateBlobBuffers[i]);
      Exit;
      end;
end;


procedure TCustomBufDataset.ReleaseSupersededBlobs(aCurrent, aKeep: TRecordBuffer);

var
  i: Integer;

begin
  for i:=0 to FieldDefs.Count-1 do
    if (FieldDefs[i].DataType in ftBlobTypes+[ftDataSet]) and not GetFieldIsNull(PByte(aCurrent),i) then
      ReleaseSupersededBlob(BlobSlot(aCurrent,i)^.BlobBuffer,aKeep,i);
end;


function TCustomBufDataset.GetBlobSlotBytes(aField: TField): TBytes;

var
  lBuffer: TRecordBuffer;
  lBlob: PBlobBuffer;

begin
  Result:=nil;
  lBuffer:=GetCurrentBuffer;
  if (lBuffer=nil) or GetFieldIsNull(PByte(lBuffer),aField.FieldNo-1) then
    Exit;
  lBlob:=BlobSlot(lBuffer,aField.FieldNo-1)^.BlobBuffer;
  if Assigned(lBlob) and (lBlob^.Size>0) then
    begin
    SetLength(Result,lBlob^.Size);
    Move(lBlob^.Buffer^,Result[0],lBlob^.Size);
    end;
end;


procedure TCustomBufDataset.ClearRecordData;

var
  r: Integer;
  lResult: TGetResult;
  pc: TRecordBuffer;

begin
  Inc(FRecordGeneration);
  FBRecordCount:=0;
  InvalidateFilteredRecs;
  FFilteredIndex:=nil;
  FFilteredLastRec:=nil;
  FFilteredCount:=0;
  SetLength(FFilteredRecs,0);
  SetLength(FFilteredPositions,0);
  if FIndexes.Count>0 then
    with DefaultBufferIndex do
      if IsInitialized then
        begin
        lResult:=ScrollFirst;
        while lResult=grOK do
          begin
          pc:=pointer(CurrentRecord);
          lResult:=ScrollForward;
          FreeRecordBuffer(pc);
          end;
        end;
  for r:=0 to FIndexes.Count-1 do
    if Assigned(FIndexes.BufIndexes[r]) then
      with FIndexes.BufIndexes[r] do
        if IsInitialized then
          begin
          pc:=SpareRecord;
          ReleaseSpareRecord;
          FreeRecordBuffer(pc);
          InitialiseIndex;
          InitialiseSpareRecord(IntAllocRecordBuffer);
          end;
  for r:=0 to Length(FUpdateBuffer)-1 do
    with FUpdateBuffer[r] do
      begin
      if Assigned(OldValuesBuffer) then
        FreeRecordBuffer(OldValuesBuffer);
      if (UpdateKind=ukDelete) and Assigned(BookmarkData.BookmarkData) then
        FreeRecordBuffer(TRecordBuffer(BookmarkData.BookmarkData));
      end;
  SetLength(FUpdateBuffer,0);
  for r:=0 to High(FBlobBuffers) do
    FreeBlobBuffer(FBlobBuffers[r]);
  for r:=0 to High(FUpdateBlobBuffers) do
    FreeBlobBuffer(FUpdateBlobBuffers[r]);
  SetLength(FBlobBuffers,0);
  SetLength(FUpdateBlobBuffers,0);
  FreeVariantBuffers;
end;


procedure TCustomBufDataset.WriteNestedRows(aStream: TStream);

var
  lWriter: TFpcBinaryDatapacketHandler;
  lIndex: TBufIndex;
  lBookmark: TBufBookmark;
  lSavedState: TDataSetState;
  lResult: TGetResult;
  lAutoInc: Longint;

begin
  lAutoInc:=FAutoIncValue;
  lWriter:=TFpcBinaryDatapacketHandler.Create(Self,aStream);
  try
    lWriter.BeginRows(lAutoInc,True);
    lIndex:=DefaultBufferIndex;
    lIndex.StoreCurrentRecIntoBookmark(@lBookmark);
    lSavedState:=SetTempState(dsFilter);
    try
      lResult:=lIndex.ScrollFirst;
      while lResult=grOK do
        begin
        FFilterBuffer:=lIndex.CurrentBuffer;
        lWriter.StoreRecord([]);
        lResult:=lIndex.ScrollForward;
        end;
    finally
      RestoreState(lSavedState);
      lIndex.GotoBookmark(@lBookmark);
    end;
  finally
    lWriter.Free;
  end;
end;


function TCustomBufDataset.GetNestedData(aField: TField; aStream: TStream; out aAutoInc: Longint): Boolean;

var
  lBuffer: TRecordBuffer;
  lBlob: PBlobBuffer;

begin
  aAutoInc:=FNestedAutoIncValues[aField.FieldNo-1];
  Result:=False;
  lBuffer:=ActiveBuffer;
  if IsEmpty then
    Exit;
  if (lBuffer=nil) or GetFieldIsNull(PByte(lBuffer),aField.FieldNo-1) then
    Exit;
  lBlob:=BlobSlot(lBuffer,aField.FieldNo-1)^.BlobBuffer;
  if (lBlob=nil) or (lBlob^.Size=0) then
    Exit;
  aStream.WriteBuffer(lBlob^.Buffer^,lBlob^.Size);
  Result:=True;
end;


procedure TCustomBufDataset.SetNestedData(aField: TField; aData: TStream; aAutoInc: Longint);

var
  lNo: Integer;
  lRec, lOldValues: TRecordBuffer;
  lOld, lNew: PBlobBuffer;

begin
  if State=dsInsert then
    begin
    Post;
    Edit;
    end;
  lNo:=aField.FieldNo-1;
  if aAutoInc>FNestedAutoIncValues[lNo] then
    FNestedAutoIncValues[lNo]:=aAutoInc;
  InternalSetToRecord(ActiveBuffer);
  lRec:=CurrentIndexBuf.CurrentBuffer;
  if not GetActiveRecordUpdateBuffer then
    begin
    FCurrentUpdateBuffer:=Length(FUpdateBuffer);
    SetLength(FUpdateBuffer,FCurrentUpdateBuffer+1);
    CurrentIndexBuf.StoreCurrentRecIntoBookmark(@FUpdateBuffer[FCurrentUpdateBuffer].BookmarkData);
    FUpdateBuffer[FCurrentUpdateBuffer].UpdateKind:=ukModify;
    FUpdateBuffer[FCurrentUpdateBuffer].OldValuesBuffer:=IntAllocRecordBuffer;
    Move(lRec^,FUpdateBuffer[FCurrentUpdateBuffer].OldValuesBuffer^,FRecordSize);
    end;
  lOldValues:=FUpdateBuffer[FCurrentUpdateBuffer].OldValuesBuffer;
  lOld:=nil;
  if not GetFieldIsNull(PByte(lRec),lNo) then
    lOld:=BlobSlot(lRec,lNo)^.BlobBuffer;
  lNew:=nil;
  if Assigned(aData) and (aData.Size>0) then
    begin
    lNew:=GetNewWriteBlobBuffer;
    lNew^.FieldNo:=-1;
    if Assigned(lOld) then
      lNew^.OrgBufID:=lOld^.OrgBufID
    else
      lNew^.OrgBufID:=-1;
    lNew^.Size:=aData.Size;
    ReAllocMem(lNew^.Buffer,lNew^.Size);
    aData.Position:=0;
    aData.ReadBuffer(lNew^.Buffer^,lNew^.Size);
    end;
  StoreBlobSlot(lRec,lNo,lNew);
  StoreBlobSlot(ActiveBuffer,lNo,lNew);
  ReleaseSupersededBlob(lOld,lOldValues,lNo);
  if Assigned(DataSetField) then
    StoreNestedRecords;
end;


procedure TCustomBufDataset.LoadNestedRecords;

var
  lParent: TCustomBufDataset;
  lStream: TMemoryStream;
  lReader: TFpcBinaryDatapacketHandler;
  lAutoInc, lPacketAutoInc: Longint;

begin
  lParent:=DataSetField.DataSet as TCustomBufDataset;
  lStream:=TMemoryStream.Create;
  try
    if lParent.GetNestedData(DataSetField,lStream,lAutoInc) then
      begin
      lStream.Position:=0;
      lReader:=TFpcBinaryDatapacketHandler.Create(Self,lStream);
      try
        lReader.BeginRows(lPacketAutoInc,False);
        if lPacketAutoInc>lAutoInc then
          lAutoInc:=lPacketAutoInc;
        IntLoadRecordsFromPacket(lReader);
      finally
        lReader.Free;
      end;
      end;
    if lAutoInc>FAutoIncValue then
      FAutoIncValue:=lAutoInc;
  finally
    lStream.Free;
  end;
end;


procedure TCustomBufDataset.ReloadNested;

begin
  if not Active then
    Exit;
  if State in dsEditModes then
    Cancel;
  FreeFieldBuffers;
  ClearBuffers;
  ClearRecordData;
  LoadNestedRecords;
  First;
end;


procedure TCustomBufDataset.StoreNestedRecords;

var
  lStream: TMemoryStream;

begin
  if not Assigned(DataSetField) or not (DataSetField.DataSet is TCustomBufDataset) then
    Exit;
  BeginParentUpdate;
  lStream:=TMemoryStream.Create;
  try
    if FBRecordCount>0 then
      WriteNestedRows(lStream);
    TCustomBufDataset(DataSetField.DataSet).SetNestedData(DataSetField,lStream,FAutoIncValue);
  finally
    lStream.Free;
    EndParentUpdate;
  end;
end;

{ TBufBlobStream }

function TBufBlobStream.Seek(Offset: Longint; Origin: Word): Longint;

begin
  Case Origin of
    soFromBeginning : FPosition:=Offset;
    soFromEnd       : FPosition:=FBlobBuffer^.Size+Offset;
    soFromCurrent   : FPosition:=FPosition+Offset;
  end;
  Result:=FPosition;
end;


function TBufBlobStream.Read(var Buffer; Count: Longint): Longint;

var ptr : pointer;

begin
  if FPosition + Count > FBlobBuffer^.Size then
    Count := FBlobBuffer^.Size-FPosition;
  ptr := FBlobBuffer^.Buffer+FPosition;
  move(ptr^, Buffer, Count);
  inc(FPosition, Count);
  result := Count;
end;

function TBufBlobStream.Write(const Buffer; Count: Longint): Longint;

var ptr : pointer;

begin
  ReAllocMem(FBlobBuffer^.Buffer, FPosition+Count);
  ptr := FBlobBuffer^.Buffer+FPosition;
  move(buffer, ptr^, Count);
  inc(FBlobBuffer^.Size, Count);
  inc(FPosition, Count);
  FModified := True;
  Result := Count;
end;

constructor TBufBlobStream.Create(Field: TBlobField; Mode: TBlobStreamMode);

var bufblob : TBufBlobField;
    CurrBuff : TRecordBuffer;

begin
  FField := Field;
  FDataSet := Field.DataSet as TCustomBufDataset;
  with FDataSet do
    if Mode = bmRead then
      begin
      if not Field.GetData(@bufblob) then
        DatabaseError(SFieldIsNull);
      if not assigned(bufblob.BlobBuffer) then
        begin
        bufblob.BlobBuffer := GetNewBlobBuffer;
        LoadBlobIntoBuffer(FieldDefs[Field.FieldNo-1], @bufblob);
        end;
      FBlobBuffer := bufblob.BlobBuffer;
      end
    else if Mode=bmWrite then
      begin
      FBlobBuffer := GetNewWriteBlobBuffer;
      FBlobBuffer^.FieldNo := Field.FieldNo;
      if Field.GetData(@bufblob) and assigned(bufblob.BlobBuffer) then
        FBlobBuffer^.OrgBufID := bufblob.BlobBuffer^.OrgBufID
      else
        FBlobBuffer^.OrgBufID := -1;
      bufblob.BlobBuffer := FBlobBuffer;

      CurrBuff := GetCurrentBuffer;
      // unset null flag for blob field
      unSetFieldIsNull(PByte(CurrBuff), Field.FieldNo-1);
      // redirect pointer in current record buffer to new write blob buffer
      inc(CurrBuff, FDataSet.FFieldBufPositions[Field.FieldNo-1]);
      Move(bufblob, CurrBuff^, FDataSet.GetFieldSize(FDataSet.FieldDefs[Field.FieldNo-1]));
      FModified := True;
      end;
end;

destructor TBufBlobStream.Destroy;
begin
  if FModified then
    begin
    // if TBufBlobStream was requested, but no data was written, then Size = 0;
    //  used by TBlobField.Clear, so in this case set Field to null
    //FField.Modified := True; // should be set to True, but TBlobField.Modified is never reset

    if not (FDataSet.State in [dsFilter, dsCalcFields, dsNewValue]) then
      begin
      if FBlobBuffer^.Size = 0 then // empty blob = IsNull
        // blob stream should be destroyed while DataSet is in write state
        SetFieldIsNull(PByte(FDataSet.GetCurrentBuffer), FField.FieldNo-1);
      FDataSet.DataEvent(deFieldChange, PtrInt(FField));
      end;
    end;
  inherited Destroy;
end;

function TCustomBufDataset.CreateBlobStream(Field: TField; Mode: TBlobStreamMode): TStream;

var bufblob : TBufBlobField;

begin
  Result := nil;
  case Mode of
    bmRead:
      if not Field.GetData(@bufblob) then Exit;
    bmWrite:
      begin
      if not (State in [dsEdit, dsInsert, dsFilter, dsCalcFields, dsRefreshFields]) then
        DatabaseErrorFmt(SNotEditing, [Name], Self);
      if Field.ReadOnly and not (State in [dsSetKey, dsFilter]) then
        DatabaseErrorFmt(SReadOnlyField, [Field.DisplayName]);
      end;
  end;
  Result := TBufBlobStream.Create(Field as TBlobField, Mode);
end;

procedure TCustomBufDataset.SetDatasetPacket(AReader: TDataPacketHandler);
begin
  if Assigned(DataSetField) then
    DatabaseError(SErrNestedNoFileName,Self);
  FPacketHandler := AReader;
  try
    Open;
  finally
    FPacketHandler := nil;
  end;
end;

procedure TCustomBufDataset.GetDatasetPacket(AWriter: TDataPacketHandler);

  procedure StoreUpdateBuffer(AUpdBuffer : TRecUpdateBuffer; var ARowState: TRowState);
  var AThisRowState : TRowState;
      AStoreUpdBuf  : Integer;
  begin
    if AUpdBuffer.UpdateKind = ukModify then
      begin
      AThisRowState := [rsvOriginal];
      ARowState:=[rsvUpdated];
      end
    else if AUpdBuffer.UpdateKind = ukDelete then
      begin
      AStoreUpdBuf:=FCurrentUpdateBuffer;
      if GetRecordUpdateBuffer(AUpdBuffer.BookmarkData,True,False) then
        repeat
          if CurrentIndexBuf.SameBookmarks(@FUpdateBuffer[FCurrentUpdateBuffer].NextBookmarkData, @AUpdBuffer.BookmarkData) then
            StoreUpdateBuffer(FUpdateBuffer[FCurrentUpdateBuffer], ARowState);
        until not GetRecordUpdateBuffer(AUpdBuffer.BookmarkData,True,True);
      FCurrentUpdateBuffer:=AStoreUpdBuf;
      AThisRowState := [rsvDeleted];
      end
    else // ie: UpdateKind = ukInsert
      ARowState := [rsvInserted];

    FFilterBuffer:=AUpdBuffer.OldValuesBuffer;
    // OldValuesBuffer is nil if the record is either inserted or inserted and then deleted
    if assigned(FFilterBuffer) then
      aWriter.StoreRecord(AThisRowState,FCurrentUpdateBuffer);
  end;

  procedure HandleUpdateBuffersFromRecord(AFindNext : boolean; ARecBookmark : TBufBookmark; var ARowState: TRowState);
  var StoreUpdBuf1,StoreUpdBuf2 : Integer;
  begin
    if not AFindNext then ARowState:=[];
    if GetRecordUpdateBuffer(ARecBookmark,True,AFindNext) then
      begin
      if FUpdateBuffer[FCurrentUpdateBuffer].UpdateKind=ukDelete then
        begin
        StoreUpdBuf1:=FCurrentUpdateBuffer;
        HandleUpdateBuffersFromRecord(True,ARecBookmark,ARowState);
        StoreUpdBuf2:=FCurrentUpdateBuffer;
        FCurrentUpdateBuffer:=StoreUpdBuf1;
        StoreUpdateBuffer(FUpdateBuffer[StoreUpdBuf1], ARowState);
        FCurrentUpdateBuffer:=StoreUpdBuf2;
        end
      else
        begin
        StoreUpdateBuffer(FUpdateBuffer[FCurrentUpdateBuffer], ARowState);
        HandleUpdateBuffersFromRecord(True,ARecBookmark,ARowState);
        end;
      end
  end;

var ScrollResult   : TGetResult;
    SavedState     : TDataSetState;
    ABookMark      : PBufBookmark;
    ATBookmark     : TBufBookmark;
    RowState       : TRowState;
    i              : Integer;

begin
  //  CheckActive;
  for i:=0 to FieldDefs.Count-1 do
    if FieldDefs[i].DataType=ftDataSet then
      begin
      if not aWriter.SupportsNestedData then
        DatabaseErrorFmt(SErrNestedDataNotSaved,[FieldDefs[i].Name],Self);
      end
    else if FieldDefs[i].HasChildDefs and not aWriter.SupportsObjectFields then
      DatabaseErrorFmt(SErrObjectFieldsNotSaved,[FieldDefs[i].Name],Self);
  ABookMark:=@ATBookmark;
  aWriter.StoreFieldDefs(FAutoIncValue);
  SavedState:=SetTempState(dsFilter);
  try
    ScrollResult:=CurrentIndexBuf.ScrollFirst;
    while ScrollResult=grOK do
      begin
      RowState:=[];
      CurrentIndexBuf.StoreCurrentRecIntoBookmark(ABookmark);
      // updates related to current record are stored first
      HandleUpdateBuffersFromRecord(False,ABookmark^,RowState);
      // now store current record
      FFilterBuffer:=CurrentIndexBuf.CurrentBuffer;
      if RowState=[] then
        aWriter.StoreRecord([])
      else
        aWriter.StoreRecord(RowState,FCurrentUpdateBuffer);

      ScrollResult:=CurrentIndexBuf.ScrollForward;
      if ScrollResult<>grOK then
        begin
        if getnextpacket>0 then
          ScrollResult := CurrentIndexBuf.ScrollForward;
        end;
      end;
    // There could be an update buffer linked to the last (spare) record
    CurrentIndexBuf.StoreSpareRecIntoBookmark(ABookmark);
    HandleUpdateBuffersFromRecord(False,ABookmark^,RowState);
    aWriter.FinalizeStoreRecords;
  finally
    RestoreState(SavedState);
  end;
end;

procedure TCustomBufDataset.LoadFromStream(AStream: TStream; Format: TDataPacketFormat);
var APacketReader : TDataPacketReader;
begin
  CheckBiDirectional;
  APacketReader:=GetPacketReader(Format, AStream);
  try
    SetDatasetPacket(APacketReader);
  finally
    APacketReader.Free;
  end;
end;

procedure TCustomBufDataset.SaveToStream(AStream: TStream; Format: TDataPacketFormat);
var APacketReaderReg : TDatapacketReaderRegistration;
    APacketWriter : TDataPacketReader;
    Fmt : TDataPacketFormat;
begin
  CheckBiDirectional;
  fmt:=Format;
  if Fmt=dfDefault then
    fmt:=DefaultWriteFileFormat;
  if fmt=dfDefault then
    APacketWriter := CreateDefaultPacketReader(AStream)
  else if GetRegisterDatapacketReader(Nil,fmt,APacketReaderReg) then
    APacketWriter := APacketReaderReg.ReaderClass.Create(Self, AStream)
  else if fmt = dfBinary then
    APacketWriter := TFpcBinaryDatapacketHandler.Create(Self, AStream)
  else
    DatabaseError(SNoReaderClassRegistered,Self);
  try
    GetDatasetPacket(APacketWriter);
  finally
    APacketWriter.Free;
  end;
end;

procedure TCustomBufDataset.LoadFromFile(const AFileName: string; Format: TDataPacketFormat);

var
  FN : String;
  AFileStream : TFileStream;

begin
  FN:=aFileName;
  if fn='' then
     FN:=FFileName;
  AFileStream := TFileStream.Create(FN,fmOpenRead);
  try
    LoadFromStream(AFileStream, Format);
  finally
    AFileStream.Free;
  end;
end;

procedure TCustomBufDataset.SaveToFile(const AFileName: string; Format: TDataPacketFormat);

var
  AFileStream : TFileStream;
  FN : String;

begin
  FN:=aFileName;
  if FN='' then
    FN:=FFileName;
  AFileStream := TFileStream.Create(FN,fmCreate);
  try
    SaveToStream(AFileStream, Format);
  finally
    AFileStream.Free;
  end;
end;

procedure TCustomBufDataset.CreateDataset;

var
  AStoreFileName: string;

begin
  CheckInactive;
  if ((Fields.Count=0) and (FieldDefs.Count=0)) then
    raise Exception.Create(SErrNoFieldsDefined);
  if ((Fields.Count=0) or (FieldDefs.Count=0)) then
    begin
    if (FieldDefs.Count>0) then
      CreateFields
    else if (Fields.Count>0) then
      InitFieldDefsFromFields;
    BindFields(True);
    end;
  if FAutoIncValue<0 then
    FAutoIncValue:=1;
  // When a FileName is set, do not read from this file; we want empty dataset
  AStoreFileName:=FFileName;
  FFileName := '';
  try
    Open;
  finally
    FFileName:=AStoreFileName;
  end;
end;

procedure TCustomBufDataset.Clear;
begin
  Close;
  FieldDefs.Clear;
  Fields.Clear;
end;

function TCustomBufDataset.BookmarkValid(ABookmark: TBookmark): Boolean;
begin
  Result:=Assigned(CurrentIndexBuf) and CurrentIndexBuf.BookmarkValid(pointer(ABookmark))
          and (PBufBookmark(ABookmark)^.BookmarkGen=FRecordGeneration);
end;

function TCustomBufDataset.CompareBookmarks(Bookmark1, Bookmark2: TBookmark): Longint;
begin
  if Bookmark1 = Bookmark2 then
    Result := 0
  else if not assigned(Bookmark1) then
    Result := 1
  else if not assigned(Bookmark2) then
    Result := -1
  else if assigned(CurrentIndexBuf) then
    Result := CurrentIndexBuf.CompareBookmarks(pointer(Bookmark1),pointer(Bookmark2))
  else
    Result := -1;
end;

procedure TCustomBufDataset.IntLoadFieldDefsFromPacket(aReader : TDataPacketHandler);

begin
  FReadFromFile := True;
  FieldDefs.Clear;
  aReader.LoadFieldDefs(FAutoIncValue);
  if DefaultFields then
    begin
    CreateFields;
    BindFields(true);
    end
  else
    begin
    AddInternalCalcFieldDefs;
    BindFields(true);
    end;
end;

procedure TCustomBufDataset.IntLoadRecordsFromPacket(aReader : TDataPacketHandler);

var
  SavedState      : TDataSetState;
  ARowState       : TRowState;
  AUpdOrder       : integer;
  i               : integer;
  DefIdx : TBufIndex;

begin
  CheckBiDirectional;
  DefIdx:=DefaultBufferIndex;
  aReader.InitLoadRecords;
  SavedState:=SetTempState(dsFilter);
  try
    while aReader.GetCurrentRecord do
      begin
      ARowState := aReader.GetRecordRowState(AUpdOrder);
      if rsvOriginal in ARowState then
        begin
        if length(FUpdateBuffer) < (AUpdOrder+1) then
          SetLength(FUpdateBuffer,AUpdOrder+1);

        FCurrentUpdateBuffer:=AUpdOrder;

        FFilterBuffer:=IntAllocRecordBuffer;
        fillchar(FFilterBuffer^,FNullmaskSize,0);
        FUpdateBuffer[FCurrentUpdateBuffer].OldValuesBuffer := FFilterBuffer;
        aReader.RestoreRecord;

        aReader.GotoNextRecord;
        if not aReader.GetCurrentRecord then
          DatabaseError(SStreamNotRecognised,Self);
        ARowState := aReader.GetRecordRowState(AUpdOrder);
        if rsvUpdated in ARowState then
          FUpdateBuffer[FCurrentUpdateBuffer].UpdateKind:= ukModify
        else
          DatabaseError(SStreamNotRecognised,Self);

        FFilterBuffer:=DefIdx.SpareBuffer;
        DefIdx.StoreSpareRecIntoBookmark(@FUpdateBuffer[FCurrentUpdateBuffer].BookmarkData);
        fillchar(FFilterBuffer^,FNullmaskSize,0);

        aReader.RestoreRecord;
        DefIdx.AddRecord;
        inc(FBRecordCount);
        end
      else if rsvDeleted in ARowState then
        begin
        if length(FUpdateBuffer) < (AUpdOrder+1) then
          SetLength(FUpdateBuffer,AUpdOrder+1);

        FCurrentUpdateBuffer:=AUpdOrder;

        FFilterBuffer:=IntAllocRecordBuffer;
        fillchar(FFilterBuffer^,FNullmaskSize,0);

        FUpdateBuffer[FCurrentUpdateBuffer].OldValuesBuffer := FFilterBuffer;
        aReader.RestoreRecord;

        FUpdateBuffer[FCurrentUpdateBuffer].UpdateKind:= ukDelete;
        DefIdx.StoreSpareRecIntoBookmark(@FUpdateBuffer[FCurrentUpdateBuffer].BookmarkData);
        DefIdx.AddRecord;
        DefIdx.RemoveRecordFromIndex(FUpdateBuffer[FCurrentUpdateBuffer].BookmarkData);
        DefIdx.StoreSpareRecIntoBookmark(@FUpdateBuffer[FCurrentUpdateBuffer].NextBookmarkData);

        for i := FCurrentUpdateBuffer+1 to high(FUpdateBuffer) do
          if DefIdx.SameBookmarks(@FUpdateBuffer[FCurrentUpdateBuffer].BookmarkData, @FUpdateBuffer[i].NextBookmarkData) then
            DefIdx.StoreSpareRecIntoBookmark(@FUpdateBuffer[i].NextBookmarkData);
        end
      else
        begin
        FFilterBuffer:=DefIdx.SpareBuffer;
        fillchar(FFilterBuffer^,FNullmaskSize,0);
        aReader.RestoreRecord;
        if rsvInserted in ARowState then
          begin
          if length(FUpdateBuffer) < (AUpdOrder+1) then
            SetLength(FUpdateBuffer,AUpdOrder+1);
          FCurrentUpdateBuffer:=AUpdOrder;
          FUpdateBuffer[FCurrentUpdateBuffer].UpdateKind:= ukInsert;
          DefIdx.StoreSpareRecIntoBookmark(@FUpdateBuffer[FCurrentUpdateBuffer].BookmarkData);
          end;

        DefIdx.AddRecord;
        inc(FBRecordCount);
        end;

      aReader.GotoNextRecord;
      end;
  finally
    RestoreState(SavedState);
  end;
  DefIdx.SetToFirstRecord;
  FAllPacketsFetched:=True;

  // rebuild indexes
  BuildIndexes;
end;

procedure TCustomBufDataset.DoFilterRecord(out Acceptable: Boolean);
begin
  Acceptable := true;
  // check user filter
  if Assigned(OnFilterRecord) then
    OnFilterRecord(Self, Acceptable);

  // check filtertext
  if Acceptable and (Length(Filter) > 0) then
    Acceptable := Boolean((FParser.ExtractFromBuffer(GetCurrentBuffer))^);
end;

procedure TCustomBufDataset.SetFilterText(const Value: String);
begin
  if Value = Filter then
    exit;

  // parse
  ParseFilter(Value);

  // call dataset method
  inherited;
  InvalidateFilteredRecs;

  // refilter dataset if filtered
  if IsCursorOpen and Filtered then Resync([]);
end;

procedure TCustomBufDataset.SetFiltered(Value: Boolean); {override;}
begin
  if Value = Filtered then
    exit;

  // pass on to ancestor
  inherited;
  InvalidateFilteredRecs;

  // only refresh if active
  if IsCursorOpen then
    Resync([]);
end;

procedure TCustomBufDataset.SetFilterOptions(Value: TFilterOptions);

begin
  inherited SetFilterOptions(Value);
  InvalidateFilteredRecs;
end;


procedure TCustomBufDataset.SetOnFilterRecord(const Value: TFilterRecordEvent);

begin
  inherited SetOnFilterRecord(Value);
  InvalidateFilteredRecs;
end;


procedure TCustomBufDataset.InternalRefresh;

var
  StoreDefaultFields: boolean;

begin
  if length(FUpdateBuffer)>0 then
    DatabaseError(SErrApplyUpdBeforeRefresh,Self);
  FRefreshing:=True;
  try
    StoreDefaultFields:=DefaultFields;
    SetDefaultFields(False);
    FreeFieldBuffers;
    ClearBuffers;
    InternalClose;
    BeforeRefreshOpenCursor;
    InternalOpen;
    SetDefaultFields(StoreDefaultFields);
  Finally
    FRefreshing:=False;
  end;
end;

procedure TCustomBufDataset.BeforeRefreshOpenCursor;
begin
  // Do nothing
end;

procedure TCustomBufDataset.DataEvent(Event: TDataEvent; Info: PtrInt);
begin
  if Event = deUpdateState then
    // Save DataSet.State set by DataSet.SetState (filter out State set by DataSet.SetTempState)
    FSavedState := State
  else if Event = deParentScroll then
    ReloadNested;
  inherited;
end;

function TCustomBufDataset.Fetch: boolean;
begin
  // Empty procedure to make it possible to use TCustomBufDataset as a memory dataset
  Result := False;
end;

function TCustomBufDataset.LoadField(FieldDef: TFieldDef; buffer: pointer; out
  CreateBlob: boolean): boolean;
begin
  // Empty procedure to make it possible to use TCustomBufDataset as a memory dataset
  CreateBlob := False;
  Result := False;
end;

function TCustomBufDataset.IsReadFromPacket: Boolean;
begin
  Result := (FPacketHandler<>nil) or (FFileName<>'') or FReadFromFile;
end;

function TCustomBufDataset.AddInternalCalcFieldDefs: Boolean;

var
  i, lIndex, lPrecision: Integer;
  lField: TField;
  lCodePage: TSystemCodePage;

begin
  Result := False;
  FieldDefs.BeginUpdate;
  try
    for i := 0 to Fields.Count-1 do
      begin
      lField := Fields[i];
      if lField.FieldKind <> fkInternalCalc then
        Continue;
      lIndex := FieldDefs.IndexOf(lField.FieldName);
      if lIndex >= 0 then
        FieldDefs[lIndex].InternalCalcField := True
      else
        begin
        lCodePage := CP_ACP;
        lPrecision := -1;
        if lField is TStringField then
          lCodePage := TStringField(lField).CodePage
        else if lField is TBCDField then
          lPrecision := TBCDField(lField).Precision
        else if lField is TFMTBCDField then
          lPrecision := TFMTBCDField(lField).Precision;
        FieldDefs.Add(lField.FieldName, lField.DataType, lField.Size, lPrecision, False, False,
          FieldDefs.Count+1, lCodePage).InternalCalcField := True;
        Result := True;
        end;
      end;
  finally
    FieldDefs.EndUpdate;
  end;
end;


procedure TCustomBufDataset.ParseFilter(const AFilter: string);
begin
  // parser created?
  if Length(AFilter) > 0 then
  begin
    if (FParser = nil) and IsCursorOpen then
    begin
      FParser := TBufDatasetParser.Create(Self);
    end;
    // is there a parser now?
    if FParser <> nil then
    begin
      // set options
      FParser.PartialMatch := not (foNoPartialCompare in FilterOptions);
      FParser.CaseInsensitive := foCaseInsensitive in FilterOptions;
      // parse expression
      FParser.ParseExpression(AFilter);
    end;
  end;
end;

function TCustomBufDataset.Locate(const KeyFields: string; const KeyValues: Variant; Options: TLocateOptions): boolean;

begin
  Result:=DoLocate(keyfields,KeyValues,Options,True);
end;

function TCustomBufDataset.DoLocate(const KeyFields: string; const KeyValues: Variant; Options: TLocateOptions; DoEvents : Boolean) : boolean;


var SearchFields    : TList;
    DBCompareStruct : TDBCompareStruct;
    ABookmark       : TBufBookmark;
    SavedState      : TDataSetState;
    FilterRecord    : TRecordBuffer;
    SavedFilterBuffer : TRecordBuffer;
    FilterAcceptable: boolean;

begin
  // Call inherited to make sure the dataset is bi-directional
  Result := inherited Locate(KeyFields,KeyValues,Options);
  CheckActive;
  if IsEmpty then exit;

  // Build the DBCompare structure
  SearchFields := TList.Create;
  try
    GetFieldList(SearchFields,KeyFields);
    if SearchFields.Count=0 then exit;
    ProcessFieldsToCompareStruct(SearchFields, nil, nil, [], Options, DBCompareStruct);
  finally
    SearchFields.Free;
  end;

  // Set the filter buffer; a filter event calling Locate gets its own back
  FilterRecord:=IntAllocRecordBuffer;
  SavedFilterBuffer:=FFilterBuffer;
  SavedState:=SetTempState(dsFilter);
  try
    FFilterBuffer:=FilterRecord + BufferOffset;
    SetFieldValues(KeyFields,KeyValues);

    // Iterate through the records until a match is found
    ABookmark.BookmarkData:=nil;
    while true do
      begin
      // try get next record
      if CurrentIndexBuf.GetRecord(@ABookmark, gmNext) <> grOK then
        // for grEOF ABookmark points to SpareRecord, which is used for storing next record(s)
        if getnextpacket = 0 then
          break;
      if IndexCompareRecords(FilterRecord, ABookmark.BookmarkData, DBCompareStruct) = 0 then
        begin
        if Filtered then
          begin
          FFilterBuffer:=pointer(ABookmark.BookmarkData) + BufferOffset;
          // The dataset state is still dsFilter at this point, so we don't have to set it.
          DoFilterRecord(FilterAcceptable);
          if FilterAcceptable then
            begin
            Result := True;
            break;
            end;
          end
        else
          begin
          Result := True;
          break;
          end;
        end;
      end;
  finally
    FFilterBuffer:=SavedFilterBuffer;
    RestoreState(SavedState);
    FreeRecordBuffer(FilterRecord);
  end;

  // If a match is found, jump to the found record
  if Result then
    begin
    ABookmark.BookmarkFlag := bfCurrent;
    if DoEvents then
      GotoBookmark(@ABookmark)
    else
      begin
      InternalGotoBookMark(@ABookmark);
      Resync([rmExact,rmCenter]);
      end;
    end;
end;

function TCustomBufDataset.Lookup(const KeyFields: string;
  const KeyValues: Variant; const ResultFields: string): Variant;
var
  bm:TBookmark;
begin
  result:=Null;
  if IsEmpty then
    exit;
  bm:=GetBookmark;
  DisableControls;
  try
    if DoLocate(KeyFields,KeyValues,[],False) then
      begin
      //  CalculateFields(ActiveBuffer); // not needed, done by Locate more than once
      result:=FieldValues[ResultFields];
      end;
    InternalGotoBookMark(pointer(bm));
    Resync([rmExact,rmCenter]);
    FreeBookmark(bm);
  finally
    EnableControls;
  end;
end;

{ TBufDataset }

procedure TBufDataset.InternalRefresh;
begin
  if (DataBase = nil) and (FFileName = '') then
    DatabaseError(SErrNoInMemoryRefresh, Self);
  if (ChangeCount>0) and FCancelChangesOnRefresh then
    CancelUpdates;
  inherited;
end;

{ TArrayBufIndex }

function TArrayBufIndex.GetBookmarkSize: integer;
begin
  Result:=Sizeof(TBufBookmark);
end;

function TArrayBufIndex.GetCurrentBuffer: Pointer;
begin
  Result:=TRecordBuffer(FRecordArray[FCurrentRecInd]);
end;

function TArrayBufIndex.GetCurrentRecord:  TRecordBuffer;
begin
  Result:=GetCurrentBuffer;
end;

function TArrayBufIndex.GetIsInitialized: boolean;
begin
  Result:=Length(FRecordArray)>0;
end;

function TArrayBufIndex.GetSpareBuffer:  TRecordBuffer;
begin
  if FLastRecInd>-1 then
    Result:= TRecordBuffer(FRecordArray[FLastRecInd])
  else
    Result := nil;
end;

function TArrayBufIndex.GetSpareRecord:  TRecordBuffer;
begin
  Result := GetSpareBuffer;
end;

constructor TArrayBufIndex.Create(const ADataset: TCustomBufDataset);
begin
  Inherited create(ADataset);
  FInitialBuffers:=10000;
  FGrowBuffer:=1000;
end;

function TArrayBufIndex.ScrollBackward: TGetResult;
begin
  if FCurrentRecInd>0 then
    begin
    dec(FCurrentRecInd);
    Result := grOK;
    end
  else
    Result := grBOF;
end;

function TArrayBufIndex.ScrollForward: TGetResult;
begin
  if FCurrentRecInd = FLastRecInd-1 then
    result := grEOF
  else
    begin
    Result:=grOK;
    inc(FCurrentRecInd);
    end;
end;

function TArrayBufIndex.GetCurrent: TGetResult;
begin
  if FLastRecInd=0 then
    Result := grError
  else
    begin
    Result := grOK;
    if FCurrentRecInd = FLastRecInd then
      dec(FCurrentRecInd);
    end;
end;

function TArrayBufIndex.ScrollFirst: TGetResult;
begin
  FCurrentRecInd:=0;
  if (FCurrentRecInd = FLastRecInd) then
    result := grEOF
  else
    result := grOk;
end;

procedure TArrayBufIndex.ScrollLast;
begin
  FCurrentRecInd:=FLastRecInd;
end;

procedure TArrayBufIndex.SetToFirstRecord;
begin
  // if FCurrentRecBuf = FLastRecBuf then the dataset is just opened and empty
  // in which case InternalFirst should do nothing (bug 7211)
  if FCurrentRecInd <> FLastRecInd then
    FCurrentRecInd := -1;
end;

procedure TArrayBufIndex.SetToLastRecord;
begin
  if FLastRecInd <> 0 then FCurrentRecInd := FLastRecInd;
end;

procedure TArrayBufIndex.StoreCurrentRecord;
begin
  FStoredRecBuf := FCurrentRecInd;
end;

procedure TArrayBufIndex.RestoreCurrentRecord;
begin
  FCurrentRecInd := FStoredRecBuf;
end;

function TArrayBufIndex.CanScrollForward: Boolean;
begin
  Result := (FCurrentRecInd < FLastRecInd-1);
end;

procedure TArrayBufIndex.DoScrollForward;
begin
  inc(FCurrentRecInd);
end;

procedure TArrayBufIndex.StoreCurrentRecIntoBookmark(const ABookmark: PBufBookmark);
begin
  with ABookmark^ do
    begin
    BookmarkInt := FCurrentRecInd;
    BookmarkData := FRecordArray[FCurrentRecInd];
    end;
end;

procedure TArrayBufIndex.StoreSpareRecIntoBookmark(const ABookmark: PBufBookmark
  );
begin
  with ABookmark^ do
    begin
    BookmarkInt := FLastRecInd;
    BookmarkData := FRecordArray[FLastRecInd];
    end;
end;

function TArrayBufIndex.GetRecordFromBookmark(ABookmark: TBufBookmark): integer;
begin
  // ABookmark.BookMarkBuf is nil if SetRecNo calls GotoBookmark
  if (ABookmark.BookmarkData<>nil) and (FRecordArray[ABookmark.BookmarkInt]<>ABookmark.BookmarkData) then
    begin
    // Start searching two records before the expected record
    if ABookmark.BookmarkInt > 2 then
      Result := ABookmark.BookmarkInt-2
    else
      Result := 0;

    while (Result<FLastRecInd) do
      begin
      if (FRecordArray[Result] = ABookmark.BookmarkData) then exit;
      inc(Result);
      end;

    Result:=0;
    while (Result<ABookmark.BookmarkInt) do
      begin
      if (FRecordArray[Result] = ABookmark.BookmarkData) then exit;
      inc(Result);
      end;

    DatabaseError(SInvalidBookmark,Self.FDataset)
    end
  else
    Result := ABookmark.BookmarkInt;
end;

procedure TArrayBufIndex.GotoBookmark(const ABookmark : PBufBookmark);
begin
  FCurrentRecInd:=GetRecordFromBookmark(ABookmark^);
end;

procedure TArrayBufIndex.InitialiseIndex;
begin
  //  FRecordArray:=nil;
  setlength(FRecordArray,FInitialBuffers);
  FCurrentRecInd:=-1;
  FLastRecInd:=-1;
end;

procedure TArrayBufIndex.InitialiseSpareRecord(const ASpareRecord:  TRecordBuffer);
begin
  FLastRecInd := 0;
  // FCurrentRecInd := 0;
  FRecordArray[0] := ASpareRecord;
end;

procedure TArrayBufIndex.ReleaseSpareRecord;
begin
  SetLength(FRecordArray,FInitialBuffers);
end;

function TArrayBufIndex.GetRecNo: integer;
begin
  Result := FCurrentRecInd+1;
end;

procedure TArrayBufIndex.SetRecNo(ARecNo: Longint);
begin
  FCurrentRecInd := ARecNo-1;
end;

procedure TArrayBufIndex.InsertRecordBeforeCurrentRecord(const ARecord:  TRecordBuffer);
begin
  inc(FLastRecInd);
  if FLastRecInd >= length(FRecordArray) then
    SetLength(FRecordArray,length(FRecordArray)+FGrowBuffer);

  Move(FRecordArray[FCurrentRecInd],FRecordArray[FCurrentRecInd+1],sizeof(Pointer)*(FLastRecInd-FCurrentRecInd));
  FRecordArray[FCurrentRecInd]:=ARecord;
  inc(FCurrentRecInd);
end;

procedure TArrayBufIndex.RemoveRecordFromIndex(const ABookmark : TBufBookmark);
var ARecordInd : integer;
begin
  ARecordInd:=GetRecordFromBookmark(ABookmark);
  Move(FRecordArray[ARecordInd+1],FRecordArray[ARecordInd],sizeof(Pointer)*(FLastRecInd-ARecordInd));
  dec(FLastRecInd);
end;

procedure TArrayBufIndex.BeginUpdate;
begin
  //  inherited BeginUpdate;
end;

procedure TArrayBufIndex.AddRecord;
var ARecord:  TRecordBuffer;
begin
  ARecord := FDataset.IntAllocRecordBuffer;
  inc(FLastRecInd);
  if FLastRecInd >= length(FRecordArray) then
    SetLength(FRecordArray,length(FRecordArray)+FGrowBuffer);
  FRecordArray[FLastRecInd]:=ARecord;
end;

procedure TArrayBufIndex.EndUpdate;
begin
  //  inherited EndUpdate;
end;


{ TDataPacketReader }

class function TDataPacketReader.RowStateToByte(const ARowState: TRowState
  ): byte;
var RowStateInt : Byte;
begin
  RowStateInt:=0;
  if rsvOriginal in ARowState then RowStateInt := RowStateInt+1;
  if rsvDeleted in ARowState then RowStateInt := RowStateInt+2;
  if rsvInserted in ARowState then RowStateInt := RowStateInt+4;
  if rsvUpdated in ARowState then RowStateInt := RowStateInt+8;
  Result := RowStateInt;
end;

class function TDataPacketReader.ByteToRowState(const AByte: Byte): TRowState;
begin
  result := [];
  if (AByte and 1)=1 then Result := Result+[rsvOriginal];
  if (AByte and 2)=2 then Result := Result+[rsvDeleted];
  if (AByte and 4)=4 then Result := Result+[rsvInserted];
  if (AByte and 8)=8 then Result := Result+[rsvUpdated];
end;

procedure TDataPacketReader.RestoreBlobField(AField: TField; ASource: pointer; ASize: integer);
var
  ABufBlobField: TBufBlobField;
begin
  FillChar(ABufBlobField,SizeOf(ABufBlobField),0);
  ABufBlobField.BlobBuffer:=FDataSet.GetNewBlobBuffer;
  ABufBlobField.BlobBuffer^.Size:=ASize;
  ReAllocMem(ABufBlobField.BlobBuffer^.Buffer, ASize);
  if ASize>0 then
    move(ASource^, ABufBlobField.BlobBuffer^.Buffer^, ASize);
  AField.SetData(@ABufBlobField);
end;

class procedure TDataPacketReader.SetFieldDefCodePage(aFieldDef: TFieldDef; aCodePage: TSystemCodePage);

begin
  TFieldDefCodePageAccess(aFieldDef).SetCodePage(aCodePage);
end;


constructor TDataPacketReader.Create(ADataSet: TCustomBufDataset; AStream: TStream);
begin
  FDataSet := ADataSet;
  FStream := AStream;
end;


function TDataPacketReader.NestedRowsDataset(aDefs: TFieldDefs): TCustomBufDataset;

var
  i: Integer;

begin
  Result := TBufDataset.Create(nil);
  try
    Result.FieldDefs.Assign(aDefs);
    for i := 0 to Result.FieldDefs.Count - 1 do
      begin
      Result.FieldDefs[i].Required := False;
      Result.FieldDefs[i].Attributes := Result.FieldDefs[i].Attributes - [faReadonly];
      end;
    Result.CreateDataset;
    Result.FAutoIncField := nil;
  except
    Result.Free;
    raise;
  end;
end;


function TDataPacketReader.LoadNestedRows(AField: TField; aRows: TCustomBufDataset): Boolean;

var
  lBytes: TBytes;
  lStream: TBytesStream;
  lReader: TFpcBinaryDatapacketHandler;
  lAutoInc: Longint;

begin
  lBytes := TCustomBufDataset(AField.DataSet).GetBlobSlotBytes(AField);
  Result := Length(lBytes) > 0;
  if not Result then
    Exit;
  lStream := TBytesStream.Create(lBytes);
  try
    lReader := TFpcBinaryDatapacketHandler.Create(aRows, lStream);
    try
      lReader.BeginRows(lAutoInc, False);
      aRows.FAutoIncValue := lAutoInc;
      aRows.IntLoadRecordsFromPacket(lReader);
    finally
      lReader.Free;
    end;
  finally
    lStream.Free;
  end;
  aRows.First;
end;


procedure TDataPacketReader.StoreNestedRows(AField: TField; aRows: TCustomBufDataset);

var
  lStream: TMemoryStream;

begin
  aRows.CheckBrowseMode;
  if aRows.FBRecordCount = 0 then
    begin
    AField.SetData(nil);
    Exit;
    end;
  lStream := TMemoryStream.Create;
  try
    aRows.WriteNestedRows(lStream);
    RestoreBlobField(AField, lStream.Memory, lStream.Size);
  finally
    lStream.Free;
  end;
end;


function TDataPacketReader.GetRowsAutoInc(aRows: TCustomBufDataset): Longint;

begin
  Result := aRows.FAutoIncValue;
end;


procedure TDataPacketReader.SetRowsAutoInc(aRows: TCustomBufDataset; aValue: Longint);

begin
  aRows.FAutoIncValue := aValue;
end;


function TDataPacketReader.GetNestedAutoInc(aIndex: Integer): Longint;

begin
  if aIndex < Length(FDataSet.FNestedAutoIncValues) then
    Result := FDataSet.FNestedAutoIncValues[aIndex]
  else
    Result := 1;
end;


procedure TDataPacketReader.SetNestedAutoInc(aIndex: Integer; aValue: Longint);

var
  i: Integer;

begin
  with FDataSet do
    begin
    if Length(FNestedAutoIncValues) < FieldDefs.Count then
      begin
      i := Length(FNestedAutoIncValues);
      SetLength(FNestedAutoIncValues, FieldDefs.Count);
      for i := i to FieldDefs.Count - 1 do
        FNestedAutoIncValues[i] := 1;
      end;
    FNestedAutoIncValues[aIndex] := aValue;
    end;
end;


class function TDataPacketReader.SupportsObjectFields: boolean;

begin
  Result := False;
end;


class function TDataPacketReader.SupportsNestedData: boolean;

begin
  Result := False;
end;


class function TFpcBinaryDatapacketHandler.SupportsObjectFields: boolean;

begin
  Result := True;
end;


class function TFpcBinaryDatapacketHandler.SupportsNestedData: boolean;

begin
  Result := True;
end;


{ TFpcBinaryDatapacketHandler }

constructor TFpcBinaryDatapacketHandler.Create(ADataSet: TCustomBufDataset; AStream: TStream);
begin
  inherited;
  FVersion := 30; // default version 3.0
end;

procedure TFpcBinaryDatapacketHandler.LoadFieldDefs(var AnAutoIncValue: integer);

var FldCount : word;
    i        : integer;
    s        : ansistring;

begin
  // Identify version
  SetLength(s, 13);
  if (Stream.Read(s[1], 13) = 13) then
    case s of
      FpcBinaryIdent1:
        FVersion := 10;
      FpcBinaryIdent2:
        FVersion := Stream.ReadByte;
      else
        DatabaseError(SStreamNotRecognised,Self.FDataset);
    end;

  // Read FieldDefs
  DataSet.FieldDefs.Clear;
  if FVersion >= 32 then
    ReadDefs(DataSet.FieldDefs)
  else
    begin
    FldCount := Stream.ReadWord;
    for i := 0 to FldCount - 1 do with DataSet.FieldDefs.AddFieldDef do
      begin
      Name := Stream.ReadAnsiString;
      Displayname := Stream.ReadAnsiString;
      Size := Stream.ReadWord;
      DataType := TFieldType(Stream.ReadWord);

      if Stream.ReadByte = 1 then
        Attributes := Attributes + [faReadonly];
      if FVersion >= 31 then
        SetFieldDefCodePage(DataSet.FieldDefs[i], Stream.ReadWord);
      end;
    end;
  Stream.ReadBuffer(i,sizeof(i));
  AnAutoIncValue := i;
  if FVersion >= 32 then
    with DataSet do
      begin
      SetLength(FNestedAutoIncValues,FieldDefs.Count);
      for i := 0 to FieldDefs.Count-1 do
        if FieldDefs[i].DataType = ftDataSet then
          FNestedAutoIncValues[i] := Stream.ReadDWord
        else
          FNestedAutoIncValues[i] := 1;
      end;

  FNullBitmapSize := (DataSet.FieldDefs.Count + 7) div 8;
  SetLength(FNullBitmap, FNullBitmapSize);
end;


procedure TFpcBinaryDatapacketHandler.ReadDefs(aDefs: TFieldDefs);

var
  i, lCount: Integer;
  lDef: TFieldDef;

begin
  lCount := Stream.ReadWord;
  for i := 0 to lCount - 1 do
    begin
    lDef := aDefs.AddFieldDef;
    lDef.Name := Stream.ReadAnsiString;
    lDef.DisplayName := Stream.ReadAnsiString;
    lDef.Size := Stream.ReadWord;
    lDef.DataType := TFieldType(Stream.ReadWord);
    if Stream.ReadByte = 1 then
      lDef.Attributes := lDef.Attributes + [faReadonly];
    SetFieldDefCodePage(lDef, Stream.ReadWord);
    ReadDefs(lDef.ChildDefs);
    end;
end;


procedure TFpcBinaryDatapacketHandler.WriteDefs(aDefs: TFieldDefs);

var
  i: Integer;
  lDef: TFieldDef;

begin
  Stream.WriteWord(aDefs.Count);
  for i := 0 to aDefs.Count - 1 do
    begin
    lDef := aDefs[i];
    Stream.WriteAnsiString(lDef.Name);
    Stream.WriteAnsiString(lDef.DisplayName);
    Stream.WriteWord(lDef.Size);
    Stream.WriteWord(Ord(lDef.DataType));
    if faReadonly in lDef.Attributes then
      Stream.WriteByte(1)
    else
      Stream.WriteByte(0);
    Stream.WriteWord(lDef.Codepage);
    if lDef.HasChildDefs then
      WriteDefs(lDef.ChildDefs)
    else
      Stream.WriteWord(0);
    end;
end;


function TFpcBinaryDatapacketHandler.NeedsVersion32: Boolean;

var
  i: Integer;

begin
  Result := False;
  for i := 0 to DataSet.FieldDefs.Count - 1 do
    if DataSet.FieldDefs[i].HasChildDefs or (DataSet.FieldDefs[i].DataType = ftVariant) then
      Exit(True);
end;


procedure TFpcBinaryDatapacketHandler.WriteVariant(const aValue: Variant);

var
  lType: Word;

begin
  lType := VarType(aValue);
  Stream.WriteWord(lType);
  case lType of
    varEmpty, varNull: ;
    varSmallint, varInteger, varSingle, varDouble, varCurrency, varDate, varBoolean,
    varShortInt, varByte, varWord, varLongWord, varInt64, varQWord:
      Stream.WriteQWord(TVarData(aValue).VQWord);
  else
    WriteUTF8String(UTF8Encode(VarToUnicodeStr(aValue)));
  end;
end;


function TFpcBinaryDatapacketHandler.ReadVariant: Variant;

var
  lType: Word;
  lData: TVarData;

begin
  lType := Stream.ReadWord;
  case lType of
    varEmpty: Result := Unassigned;
    varNull: Result := Null;
    varSmallint, varInteger, varSingle, varDouble, varCurrency, varDate, varBoolean,
    varShortInt, varByte, varWord, varLongWord, varInt64, varQWord:
      begin
      FillChar(lData, SizeOf(lData), 0);
      lData.VType := lType;
      lData.VQWord := Stream.ReadQWord;
      Result := Variant(lData);
      end;
    varOleStr, varUString:
      Result := UTF8Decode(ReadUTF8String);
  else
    Result := ReadUTF8String;
  end;
end;

procedure TFpcBinaryDatapacketHandler.StoreFieldDefs(AnAutoIncValue: integer);
var i : integer;
    s : AnsiString;
begin
  if (FVersion = 30) and NeedsVersion32 then
    FVersion := 32
  else if (FVersion = 30) and HasCodePages then
    FVersion := 31;
  S:=FpcBinaryIdent2;
  Stream.Write(S[1], length(S));
  Stream.WriteByte(FVersion);

  if FVersion >= 32 then
    WriteDefs(DataSet.FieldDefs)
  else
    begin
    Stream.WriteWord(DataSet.FieldDefs.Count);
    for i := 0 to DataSet.FieldDefs.Count - 1 do with DataSet.FieldDefs[i] do
      begin
      Stream.WriteAnsiString(Name);
      Stream.WriteAnsiString(DisplayName);
      Stream.WriteWord(Size);
      Stream.WriteWord(ord(DataType));

      if faReadonly in Attributes then
        Stream.WriteByte(1)
      else
        Stream.WriteByte(0);
      if FVersion >= 31 then
        Stream.WriteWord(Codepage);
      end;
    end;
  i := AnAutoIncValue;
  Stream.WriteBuffer(i,sizeof(i));
  if FVersion >= 32 then
    for i := 0 to DataSet.FieldDefs.Count - 1 do
      if DataSet.FieldDefs[i].DataType = ftDataSet then
        Stream.WriteDWord(DataSet.FNestedAutoIncValues[i]);

  FNullBitmapSize := (DataSet.FieldDefs.Count + 7) div 8;
  SetLength(FNullBitmap, FNullBitmapSize);
end;

function TFpcBinaryDatapacketHandler.HasCodePages: Boolean;

var
  i: integer;

begin
  Result := False;
  for i := 0 to DataSet.FieldDefs.Count - 1 do
    with DataSet.FieldDefs[i] do
      if (DataType in [ftString, ftFixedChar, ftMemo]) and (Codepage <> CP_ACP) then
        Exit(True);
end;


function TFpcBinaryDatapacketHandler.ReadUTF8String: UTF8String;

var
  lValue: RawByteString;

begin
  lValue := Stream.ReadAnsiString;
  SetCodePage(lValue, CP_UTF8, False);
  Result := lValue;
end;


procedure TFpcBinaryDatapacketHandler.WriteUTF8String(const aValue: UTF8String);

var
  lValue: RawByteString;

begin
  lValue := aValue;
  SetCodePage(lValue, CP_ACP, False);
  Stream.WriteAnsiString(lValue);
end;


procedure TFpcBinaryDatapacketHandler.BeginRows(var aAutoInc: Longint; aWrite: Boolean);

var
  i: Integer;
  lValue: Longint;

begin
  FVersion:=32;
  FRawRows:=True;
  FNullBitmapSize:=(DataSet.FieldDefs.Count+7) div 8;
  SetLength(FNullBitmap,FNullBitmapSize);
  if aWrite then
    Stream.WriteBuffer(aAutoInc,SizeOf(aAutoInc))
  else
    Stream.ReadBuffer(aAutoInc,SizeOf(aAutoInc));
  for i:=0 to DataSet.FieldDefs.Count-1 do
    if DataSet.FieldDefs[i].DataType=ftDataSet then
      if aWrite then
        Stream.WriteDWord(GetNestedAutoInc(i))
      else
        begin
        lValue:=Stream.ReadDWord;
        if lValue>GetNestedAutoInc(i) then
          SetNestedAutoInc(i,lValue);
        end;
end;


procedure TFpcBinaryDatapacketHandler.StoreRawRecord;

var
  i: Integer;
  lBuffer: TRecordBuffer;
  lValue: Pointer;
  lBlob: PBlobBuffer;
  L: Cardinal;

begin
  with DataSet do
    begin
    lBuffer := GetCurrentBuffer;
    FillByte(FNullBitmap[0], FNullBitmapSize, 0);
    for i := 0 to FieldDefs.Count - 1 do
      if GetFieldIsNull(PByte(lBuffer), i) then
        SetFieldIsNull(PByte(FNullBitmap), i);
    Stream.WriteBuffer(FNullBitmap[0], FNullBitmapSize);
    for i := 0 to FieldDefs.Count - 1 do
      begin
      if GetFieldIsNull(PByte(lBuffer), i) then
        Continue;
      lValue := lBuffer + FFieldBufPositions[i];
      if FieldDefs[i].DataType in BlobFieldTypes then
        begin
        lBlob := PBufBlobField(lValue)^.BlobBuffer;
        if Assigned(lBlob) then
          L := lBlob^.Size
        else
          L := 0;
        Stream.WriteDWord(L);
        if L > 0 then
          Stream.WriteBuffer(lBlob^.Buffer^, L);
        end
      else if FieldDefs[i].DataType = ftVariant then
        begin
        if Assigned(PPointer(lValue)^) then
          WriteVariant(PVariant(PPointer(lValue)^)^)
        else
          WriteVariant(Null);
        end
      else
        Stream.WriteBuffer(lValue^, GetFieldSize(FieldDefs[i]));
      end;
    end;
end;


procedure TFpcBinaryDatapacketHandler.RestoreRawRecord;

var
  i: Integer;
  lBuffer: TRecordBuffer;
  lValue: Pointer;
  lBlob: PBlobBuffer;
  L: Cardinal;

begin
  with DataSet do
    begin
    lBuffer := GetCurrentBuffer;
    Stream.ReadBuffer(FNullBitmap[0], FNullBitmapSize);
    for i := 0 to FieldDefs.Count - 1 do
      begin
      lValue := lBuffer + FFieldBufPositions[i];
      FillChar(lValue^, GetFieldSize(FieldDefs[i]), 0);
      if GetFieldIsNull(PByte(FNullBitmap), i) then
        begin
        SetFieldIsNull(PByte(lBuffer), i);
        Continue;
        end;
      unSetFieldIsNull(PByte(lBuffer), i);
      if FieldDefs[i].DataType in BlobFieldTypes then
        begin
        L := Stream.ReadDWord;
        lBlob := GetNewBlobBuffer;
        lBlob^.Size := L;
        ReAllocMem(lBlob^.Buffer, L);
        if L > 0 then
          Stream.ReadBuffer(lBlob^.Buffer^, L);
        PBufBlobField(lValue)^.BlobBuffer := lBlob;
        end
      else if FieldDefs[i].DataType = ftVariant then
        PPointer(lValue)^ := NewVariantBuffer(ReadVariant)
      else
        Stream.ReadBuffer(lValue^, GetFieldSize(FieldDefs[i]));
      end;
    end;
end;


procedure TFpcBinaryDatapacketHandler.InitLoadRecords;
begin
  //  Do nothing
end;

function TFpcBinaryDatapacketHandler.GetCurrentRecord: boolean;
var Buf : byte;
begin
  Result := (Stream.Read(Buf,1)=1) and (Buf=$fe);
end;

function TFpcBinaryDatapacketHandler.GetRecordRowState(out AUpdOrder : Integer) : TRowState;
var Buf : byte;
begin
  Stream.Read(Buf,1);
  Result := ByteToRowState(Buf);
  if Result<>[] then
    Stream.ReadBuffer(AUpdOrder,sizeof(integer))
  else
    AUpdOrder := 0;
end;

procedure TFpcBinaryDatapacketHandler.GotoNextRecord;
begin
  //  Do Nothing
end;

procedure TFpcBinaryDatapacketHandler.RestoreRecord;
var
  AField: TField;
  i: integer;
  L: cardinal;
  B: TBytes;
  RawBuffer: TRecordBuffer;
begin
  if FRawRows then
    begin
    RestoreRawRecord;
    Exit;
    end;
  with DataSet do
    case FVersion of
      10:
        Stream.ReadBuffer(GetCurrentBuffer^, FRecordSize);  // Ugly because private members of ADataset are used...
      20, 30, 31, 32:
        begin
        // Restore field's Null bitmap
        Stream.ReadBuffer(FNullBitmap[0], FNullBitmapSize);
        // Restore field's data
        for i:=0 to FieldDefs.Count-1 do
          begin
          if (FVersion >= 32) and (FieldDefs[i].DataType in [ftADT,ftArray]) then
            begin
            RawBuffer := GetCurrentBuffer;
            if GetFieldIsNull(PByte(FNullBitmap), i) then
              begin
              FillChar((RawBuffer+FFieldBufPositions[i])^, GetFieldSize(FieldDefs[i]), 0);
              SetFieldIsNull(PByte(RawBuffer), i);
              end
            else
              begin
              Stream.ReadBuffer((RawBuffer+FFieldBufPositions[i])^, GetFieldSize(FieldDefs[i]));
              unSetFieldIsNull(PByte(RawBuffer), i);
              end;
            continue;
            end;
          AField := Fields.FieldByNumber(FieldDefs[i].FieldNo);
          // This is actually wrong, because if there is data in the stream, we must read it.
          if AField=nil then continue;
          if GetFieldIsNull(PByte(FNullBitmap), i) then
            AField.SetData(nil)
          else if (FVersion >= 32) and (AField.DataType = ftVariant) then
            AField.AsVariant := ReadVariant
          else if AField.DataType in AnsiStringFieldTypes then
            begin
            if FVersion >= 31 then
              AField.AsUTF8String := ReadUTF8String
            else
              AField.AsAnsiString := Stream.ReadAnsiString;
            end
          else if AField.DataType in UnicodeStringFieldTypes then
            begin
            if FVersion=20 then
              AField.AsUnicodeString := Stream.ReadAnsiString
            else
              AField.AsUnicodeString := Stream.ReadUnicodeString
            end
          else
            begin
            if AField.DataType in VarLenFieldTypes then
              L := Stream.ReadDWord
            else
              L := AField.DataSize;
            SetLength(B, L);
            if L > 0 then
              Stream.ReadBuffer(B[0], L);
            if AField.DataType in BlobFieldTypes then
              RestoreBlobField(AField, @B[0], L)
            else if aField.DataType=ftVarBytes then
              aField.AsBytes:=B // Treats data specially, so we set bytes
            else
              AField.SetData(@B[0], False);  // set it to the FilterBuffer
            end;
          end;
        end;
    end;
end;

procedure TFpcBinaryDatapacketHandler.StoreRecord(ARowState: TRowState; AUpdOrder : integer);
var
  AField: TField;
  i: integer;
  L: cardinal;
  B: TBytes;
  RawBuffer: TRecordBuffer;
begin
  // Record header
  Stream.WriteByte($fe);
  Stream.WriteByte(RowStateToByte(ARowState));
  if ARowState<>[] then
    Stream.WriteBuffer(AUpdOrder,sizeof(integer));
  if FRawRows then
    begin
    StoreRawRecord;
    Exit;
    end;

  // Record data
  with DataSet do
    case FVersion of
      10:
        Stream.WriteBuffer(GetCurrentBuffer^, FRecordSize); // Old 1.0 version
      20, 30, 31, 32:
        begin
        // store fields Null bitmap
        FillByte(FNullBitmap[0], FNullBitmapSize, 0);
        RawBuffer := GetCurrentBuffer;
        for i:=0 to FieldDefs.Count-1 do
          if (FVersion >= 32) and (FieldDefs[i].DataType in [ftADT,ftArray]) then
            begin
            if GetFieldIsNull(PByte(RawBuffer), i) then
              SetFieldIsNull(PByte(FNullBitmap), i);
            end
          else
            begin
            AField := Fields.FieldByNumber(FieldDefs[i].FieldNo);
            if assigned(AField) and AField.IsNull then
              SetFieldIsNull(PByte(FNullBitmap), i);
            end;
        Stream.WriteBuffer(FNullBitmap[0], FNullBitmapSize);

        for i:=0 to FieldDefs.Count-1 do
          begin
          if (FVersion >= 32) and (FieldDefs[i].DataType in [ftADT,ftArray]) then
            begin
            if not GetFieldIsNull(PByte(RawBuffer), i) then
              Stream.WriteBuffer((RawBuffer+FFieldBufPositions[i])^, GetFieldSize(FieldDefs[i]));
            continue;
            end;
          AField := Fields.FieldByNumber(FieldDefs[i].FieldNo);
          if not assigned(AField) or AField.IsNull then continue;
          if (FVersion >= 32) and (AField.DataType = ftVariant) then
            WriteVariant(AField.AsVariant)
          else if AField.DataType in AnsiStringFieldTypes then
            begin
            if FVersion >= 31 then
              WriteUTF8String(AField.AsUTF8String)
            else
              Stream.WriteAnsiString(AField.AsAnsiString);
            end
          else if AField.DataType in UnicodeStringFieldTypes then
            Stream.WriteUnicodeString(AField.AsUnicodeString)
          else
            begin
            if AField.DataType=ftDataSet then
              B := GetBlobSlotBytes(AField)
            else
              B := AField.AsBytes;
            L := length(B);
            if AField.DataType in VarLenFieldTypes then
              Stream.WriteDWord(L);
            if L > 0 then
              Stream.WriteBuffer(B[0], L);
            end;
          end;
        end;
    end;
end;

procedure TFpcBinaryDatapacketHandler.FinalizeStoreRecords;
begin
  //  Do nothing
end;

class function TFpcBinaryDatapacketHandler.RecognizeStream(AStream: TStream): boolean;
var s : ansistring;
begin
  SetLength(s, 13);
  if (AStream.Read(s[1], 13) = 13) then
    case s of
      FpcBinaryIdent1,
      FpcBinaryIdent2:
        Result := True;
      else
        Result := False;
    end;
end;

{ TUniDirectionalBufIndex }

function TUniDirectionalBufIndex.GetBookmarkSize: integer;
begin
  // In principle there are no bookmarks, and the size should be 0.
  // But there is quite some code in TCustomBufDataset that relies on
  // an existing bookmark of the TBufBookmark type.
  // This code could be moved to the TBufIndex but that would make things
  // more complicated and probably slower. So use a 'fake' bookmark of
  // size TBufBookmark.
  // When there are other TBufIndexes which also need special bookmark code
  // this can be adapted.
  Result:=sizeof(TBufBookmark);
end;

function TUniDirectionalBufIndex.GetCurrentBuffer: Pointer;
begin
  result := FSPareBuffer;
end;

function TUniDirectionalBufIndex.GetCurrentRecord:  TRecordBuffer;
begin
  Result:=Nil;
  //  Result:=inherited GetCurrentRecord;
end;

function TUniDirectionalBufIndex.GetIsInitialized: boolean;
begin
  Result := Assigned(FSPareBuffer);
end;

function TUniDirectionalBufIndex.GetSpareBuffer:  TRecordBuffer;
begin
  result := FSPareBuffer;
end;

function TUniDirectionalBufIndex.GetSpareRecord:  TRecordBuffer;
begin
  result := FSPareBuffer;
end;

function TUniDirectionalBufIndex.ScrollBackward: TGetResult;
begin
  result := grError;
end;

function TUniDirectionalBufIndex.ScrollForward: TGetResult;
begin
  result := grOk;
end;

function TUniDirectionalBufIndex.GetCurrent: TGetResult;
begin
  result := grOk;
end;

function TUniDirectionalBufIndex.ScrollFirst: TGetResult;
begin
  Result:=grError;
end;

procedure TUniDirectionalBufIndex.ScrollLast;
begin
  DatabaseError(SUniDirectional);
end;

procedure TUniDirectionalBufIndex.SetToFirstRecord;
begin
  // for UniDirectional datasets should be [Internal]First valid method call
  // do nothing
end;

procedure TUniDirectionalBufIndex.SetToLastRecord;
begin
  DatabaseError(SUniDirectional);
end;

procedure TUniDirectionalBufIndex.StoreCurrentRecord;
begin
  DatabaseError(SUniDirectional);
end;

procedure TUniDirectionalBufIndex.RestoreCurrentRecord;
begin
  DatabaseError(SUniDirectional);
end;

function TUniDirectionalBufIndex.CanScrollForward: Boolean;
begin
  // should return true if next record is already fetched
  result := false;
end;

procedure TUniDirectionalBufIndex.DoScrollForward;
begin
  // do nothing
end;

procedure TUniDirectionalBufIndex.StoreCurrentRecIntoBookmark(const ABookmark: PBufBookmark);
begin
  // do nothing
end;

procedure TUniDirectionalBufIndex.StoreSpareRecIntoBookmark(const ABookmark: PBufBookmark);
begin
  // do nothing
end;

procedure TUniDirectionalBufIndex.GotoBookmark(const ABookmark: PBufBookmark);
begin
  DatabaseError(SUniDirectional);
end;

procedure TUniDirectionalBufIndex.InitialiseIndex;
begin
  // do nothing
end;

procedure TUniDirectionalBufIndex.InitialiseSpareRecord(const ASpareRecord:  TRecordBuffer);
begin
  FSPareBuffer:=ASpareRecord;
end;

procedure TUniDirectionalBufIndex.ReleaseSpareRecord;
begin
  FSPareBuffer:=nil;
end;

function TUniDirectionalBufIndex.GetRecNo: Longint;
begin
  Result := -1;
end;

procedure TUniDirectionalBufIndex.SetRecNo(ARecNo: Longint);
begin
  DatabaseError(SUniDirectional);
end;

procedure TUniDirectionalBufIndex.BeginUpdate;
begin
  // Do nothing
end;

procedure TUniDirectionalBufIndex.AddRecord;
var
  h,i: integer;
begin
  // Release unneeded blob buffers, in order to save memory
  // TDataSet has own buffer of records, so do not release blobs until they can be referenced
  with FDataSet do
    begin
    h := high(FBlobBuffers) - BufferCount*BlobFieldCount;
    if h > 10 then //Free in batches, starting with oldest (at beginning)
      begin
      for i := 0 to h do
        FreeBlobBuffer(FBlobBuffers[i]);
      FBlobBuffers := Copy(FBlobBuffers, h+1, high(FBlobBuffers)-h);
      end;
    end;
end;

procedure TUniDirectionalBufIndex.InsertRecordBeforeCurrentRecord(const ARecord:  TRecordBuffer);
begin
  // Do nothing
end;

procedure TUniDirectionalBufIndex.RemoveRecordFromIndex(const ABookmark: TBufBookmark);
begin
  DatabaseError(SUniDirectional);
end;

procedure TUniDirectionalBufIndex.OrderCurrentRecord;
begin
  // Do nothing
end;

procedure TUniDirectionalBufIndex.EndUpdate;
begin
  // Do nothing
end;


initialization
  setlength(RegisteredDatapacketReaders,0);
finalization
  setlength(RegisteredDatapacketReaders,0);
end.
