{$MODE OBJFPC}
{$Modeswitch advancedrecords}

{ The methods and properties in the extended RTTI of a record whose extended
  field table has no entry: a record without fields, a record whose fields
  the RTTI directive leaves out, and a record without fields whose methods are
  all left out; and, as a control, a record with a listed field }

program texrttinofield;

uses typinfo, sysutils, uexrttiutil;

type
  {$RTTI EXPLICIT PROPERTIES([vcPublic]) FIELDS([vcPublic]) METHODS([vcPublic])}
  TRecordNoField = record
  public
    procedure MethodA;
    function GetValue: Integer;
    property Value: Integer read GetValue;
  end;

type
  {$RTTI EXPLICIT PROPERTIES([vcPublic]) FIELDS([]) METHODS([vcPublic])}
  TRecordFieldsLeftOut = record
  public
    Hidden: Integer;
    procedure MethodB;
  end;

type
  {$RTTI EXPLICIT PROPERTIES([vcPublic]) FIELDS([vcPublic]) METHODS([vcPublic])}
  TRecordNoMethodListed = record
  private
    function GetValue: Integer;
  public
    property Value: Integer read GetValue;
  end;

type
  {$RTTI EXPLICIT PROPERTIES([vcPublic]) FIELDS([vcPublic]) METHODS([vcPublic])}
  TRecordWithField = record
  public
    Listed: Integer;
    procedure MethodC;
    function GetValue: Integer;
    property Value: Integer read GetValue;
  end;

function TRecordNoMethodListed.GetValue: Integer;
begin
  Result:=2;
end;

procedure TRecordWithField.MethodC;
begin
end;

function TRecordWithField.GetValue: Integer;
begin
  Result:=3;
end;

procedure TRecordNoField.MethodA;
begin
end;

function TRecordNoField.GetValue: Integer;
begin
  Result:=1;
end;

procedure TRecordFieldsLeftOut.MethodB;
begin
end;

var
  RD: PRecordData;
  A: PRecordMethodInfoTable;
  aCount: Integer;

begin
  RD:=PRecordData(GetTypeData(TypeInfo(TRecordNoField)));
  AssertEquals('No field: field count',0,Integer(RD^.ExtendedFields^.FieldCount));
  aCount:=GetMethodList(PTypeInfo(TypeInfo(TRecordNoField)),A,False,[]);
  AssertEquals('No field: method count',2,aCount);
  AssertEquals('No field: method 0','MethodA',A^[0]^.Name);
  AssertEquals('No field: method 1','GetValue',A^[1]^.Name);
  FreeMem(A);
  AssertEquals('No field: property count',1,Integer(RD^.ExRTTITable^.PropCount));
  AssertEquals('No field: property 0','Value',RD^.ExRTTITable^.Prop[0]^.Info^.Name);

  RD:=PRecordData(GetTypeData(TypeInfo(TRecordFieldsLeftOut)));
  AssertEquals('Fields left out: field count',0,Integer(RD^.ExtendedFields^.FieldCount));
  aCount:=GetMethodList(PTypeInfo(TypeInfo(TRecordFieldsLeftOut)),A,False,[]);
  AssertEquals('Fields left out: method count',1,aCount);
  AssertEquals('Fields left out: method 0','MethodB',A^[0]^.Name);
  FreeMem(A);

  RD:=PRecordData(GetTypeData(TypeInfo(TRecordNoMethodListed)));
  AssertEquals('No method listed: method count',0,Integer(RD^.MethodTable^.Count));
  AssertEquals('No method listed: property count',1,Integer(RD^.ExRTTITable^.PropCount));
  AssertEquals('No method listed: property 0','Value',RD^.ExRTTITable^.Prop[0]^.Info^.Name);

  { a field table with an entry: unchanged by the alignment above }
  RD:=PRecordData(GetTypeData(TypeInfo(TRecordWithField)));
  AssertEquals('With field: field count',1,Integer(RD^.ExtendedFields^.FieldCount));
  aCount:=GetMethodList(PTypeInfo(TypeInfo(TRecordWithField)),A,False,[]);
  AssertEquals('With field: method count',2,aCount);
  AssertEquals('With field: method 0','MethodC',A^[0]^.Name);
  AssertEquals('With field: method 1','GetValue',A^[1]^.Name);
  FreeMem(A);
  AssertEquals('With field: property count',1,Integer(RD^.ExRTTITable^.PropCount));
  AssertEquals('With field: property 0','Value',RD^.ExRTTITable^.Prop[0]^.Info^.Name);
end.
