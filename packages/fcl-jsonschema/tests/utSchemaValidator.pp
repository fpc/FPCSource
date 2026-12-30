{
    This file is part of the Free Component Library

    Testsuite for JSONSchema validator
    Copyright (c) 2024 by Michael Van Canneyt michael@freepascal.org

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

unit utSchemaValidator;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fpjson, fpjson.schema.types, fpjson.schema.schema, fpjson.schema.validator,
  fpjson.schema.testutils;

Type

  { TTestSchemaValidator }

  TTestSchemaValidator = Class(TSchemaTestCase)
  private
    FSchema: TJSONSchema;
    FValidator: TJSONSchemaValidator;
    FRemote: TJSONSchema;
    function AddPrefixItem(aType: TSchemaSimpleType): TJSONSchema;
  Public
    Procedure SetUp; override;
    Procedure TearDown; override;
    Procedure AssertValid(const Msg : String;aJSON : TJSONData);
    Procedure AssertValid(const Msg : String;aJSON : TJSONStringType);
    Procedure AssertInValid(const Msg : String;aJSON : TJSONData);
    Procedure AssertInValid(const Msg : String;aJSON : TJSONStringType);
    Procedure SetSchemaJSON(const aJSON : TJSONStringType);
    Property Validator : TJSONSchemaValidator Read FValidator;
    Property Schema : TJSONSchema Read FSchema;

  protected
    procedure ResolveRemote(Sender : TObject; const aRef : String; var aSchema : TJSONSchema);
    procedure AssertInvalidJSON(const aSchema, aValid, aInvalid : String);
    Procedure AssertFirstError(const aJSON, aPath : String; aKeyword : TJSONSchemaKeyword);  Published
    Procedure TestHookup;
    Procedure TestAny;
    Procedure TestNone;
    procedure TestTypeString;
    procedure TestTypeInteger;
    procedure TestTypeBoolean;
    procedure TestTypeNumber;
    procedure TestTypeNull;
    procedure TestTypeObject;
    procedure TestTypeArray;
    procedure TestTypes;
    procedure TestConstString;
    procedure TestConstBoolean;
    procedure TestConstInteger;
    procedure TestConstArray;
    procedure TestConstObject;
    Procedure TestNumericMinimum;
    Procedure TestNumericExclusiveMinimum;
    Procedure TestNumericMaximum;
    Procedure TestNumericExclusiveMaximum;
    Procedure TestNumericMultipleOf;
    Procedure TestStringMinLength;
    Procedure TestStringMaxLength;
    Procedure TestStringPattern;
    procedure TestEnum;
    Procedure TestArrayMinItems;
    Procedure TestArrayMaxItems;
    Procedure TestArrayContains;
    Procedure TestArrayMinContains;
    Procedure TestArrayMaxContains;
    Procedure TestArrayPrefixItems;
    procedure TestArrayItems;
    procedure TestArrayItemsPrefixItems;
    procedure TestArrayUniqueItems;
    procedure TestObjectMinProperties;
    procedure TestObjectMaxProperties;
    procedure TestObjectRequired;
    procedure TestObjectDependentRequired;
    procedure TestObjectProperties;
    Procedure TestIfThen;
    Procedure TestIfElse;
    Procedure TestAnyOf;
    Procedure TestAllOf;
    Procedure TestOneOf;
    Procedure TestNot;
    Procedure TestRef;
    Procedure TestAdditionalPropertiesDeclared;
    Procedure TestAdditionalPropertiesExtra;
    Procedure TestEarlierErrorIsKept;
    Procedure TestRefTargetIsChecked;
    Procedure TestRefInProperty;
    Procedure TestRefNestedDefinitions;
    Procedure TestMinContainsReader;
    Procedure TestMinContainsLoader;
    Procedure TestMessagesOfRefInPrefixItems;
    Procedure TestTupleItems;
    Procedure TestItemsArrayOfOne;
    Procedure TestAdditionalItems;
    Procedure TestAdditionalItemsWithoutTuple;
    Procedure TestTupleItemsLoader;
    Procedure TestTupleItemsWriter;
    Procedure TestRefToListElement;
    Procedure TestRefSiblingsInDraft7;
    Procedure TestDefaultSchema;
    Procedure TestContainsNotEvaluatingIn201909;
    Procedure TestRecursiveRef;
    Procedure TestRecursiveRefWithoutAnchor;
    Procedure TestUnresolvedRefFails;
    Procedure TestUnresolvedRefUnderNotFails;
    Procedure TestIgnoreUnresolvedRefs;
    Procedure TestRefRelativeToId;
    Procedure TestRefWithEscapedPointer;
    Procedure TestRefIntoSingleItems;
    Procedure TestRefResolvedByHandler;
    Procedure TestDynamicRef;
    Procedure TestEmptyEnum;
    Procedure TestPatternCountsCharacters;
    Procedure TestPatternUnicodeCategories;
    Procedure TestMetaSchemaWithoutValidation;
    Procedure TestDependenciesDraft7;
    Procedure TestConstIgnoresKeyOrder;
    Procedure TestEnumComparesNumbers;
    Procedure TestZeroLimits;
    Procedure TestElseWithoutThen;
    Procedure TestIntegerType;
    Procedure TestStringLengthInCharacters;
    Procedure TestMultipleOfFraction;
    Procedure TestUniqueItemsIgnoresKeyOrder;
    Procedure TestErrorInAllOf;
    Procedure TestErrorInClosestAnyOfBranch;
    Procedure TestErrorInOneOfBranch;
    Procedure TestErrorInItems;
    Procedure TestErrorForForbiddenProperty;
    Procedure TestDependentSchemasOnObject;
    Procedure TestUnevaluatedProperties;
    Procedure TestUnevaluatedPropertiesSeeAllOf;
    Procedure TestUnevaluatedPropertiesIgnoreFailedBranch;
    Procedure TestUnevaluatedPropertiesSeeIfWithoutThen;
    Procedure TestUnevaluatedPropertiesIgnoreNot;
    Procedure TestUnevaluatedItems;
    Procedure TestUnevaluatedItemsSeeContains;
  end;

implementation

uses jsonparser, fpjson.schema.reader, fpjson.schema.loader, fpjson.schema.writer;

Const
  SJSONNull        = 'null';
  SJSONString1     = '"foo"';
  SJSONString2     = '"bar"';
  SJSONInteger     = '42';
  SJSONFloat       = '3.1415';
  SJSONBool        = 'true';
  SJSONBoolFalse   = 'false';
  SJSONArray1      = '['+SJSONString1+']';
  SJSONArray1a     = '['+SJSONString1+','+SJSONString2+']';
  SJSONArray2      = '['+SJSONString1+','+SJSONInteger+']';
  SJSONArray3      = '['+SJSONString1+','+SJSONInteger+','+SJSONFloat+']';
  SJSONArrayNull   = '['+SJSONString1+','+SJSONInteger+','+SJSONNull+']';
  SJSONArrayOnlyNull3 = '['+SJSONNull+','+SJSONNull+','+SJSONNull+']';
  SJSONArrayOnlyNull2 = '['+SJSONNull+','+SJSONNull+']';
  SJSONArrayOnlyNull1 = '['+SJSONNull+']';
  SJSONArrayEmpty  = '[]';
  SJSONArray2Nulls = '['+SJSONString1+','+SJSONInteger+','+SJSONNull+','+SJSONNull+']';
  SJSONArray3Nulls = '['+SJSONString1+','+SJSONInteger+','+SJSONNull+','+SJSONNull+','+SJSONNull+']';
  SJSONArray2NullsA = '['+SJSONString1+','+SJSONInteger+','+SJSONNull+','+SJSONNull+','+SJSONInteger+']';
  SJSONObjectEmpty = '{}';
  SJSONObject1     = '{"one":"foo"}';
  SJSONObject2     = '{"one":"foo","two":"bar"}';
  SJSONObject3     = '{"one":"foo","two":"bar","count":42}';
  SEmailPattern    = '^[a-zA-Z0-9._%+-]+@[a-zA-Z0-9.-]+\.[a-zA-Z]{2,}$';

{ TTestSchemaValidator }

procedure TTestSchemaValidator.SetUp;
begin
  inherited SetUp;
  FValidator:=TJSONSchemaValidator.Create(Nil);
  FSchema:=TJSONSchema.Create;
end;

procedure TTestSchemaValidator.TearDown;
begin
  FreeAndNil(FValidator);
  FreeAndNil(FSchema);
  inherited TearDown;
end;

procedure TTestSchemaValidator.AssertValid(const Msg : String;aJSON: TJSONStringType);
var
  D : TJSONData;

begin
  D:=GetJSON(aJSON,True);
  try
    AssertValid(Msg,D);
  finally
    D.Free;
  end;
end;

procedure TTestSchemaValidator.AssertInValid(const Msg: String; aJSON: TJSONStringType);
var
  D : TJSONData;

begin
  D:=GetJSON(aJSON,True);
  try
    AssertInValid(Msg,D);
  finally
    D.Free;
  end;
end;

procedure TTestSchemaValidator.SetSchemaJSON(const aJSON: TJSONStringType);

var
  aReader : TJsonSchemaReader;

begin
  aReader:=TJsonSchemaReader.Create(Nil);
  try
    aReader.ReadFromString(Schema,aJSON);
  finally
    aReader.Free;
  end;
end;

procedure TTestSchemaValidator.AssertInValid(const Msg: String; aJSON: TJSONData);
begin
  FValidator.Reset;
  AssertFalse(Msg,FValidator.ValidateJSON(aJSON,Schema));
end;

procedure TTestSchemaValidator.TestHookup;
begin
  AssertNotNull('Schema',Schema);
  AssertNotNull('Validator',Validator);
  AssertEquals('Validator empty',0,Validator.Messages.Count);
end;

procedure TTestSchemaValidator.TestAny;
begin
  Schema.MatchType:=smAny;
  AssertValid('String',SJSONString1);
  AssertValid('Integer',SJSONInteger);
  AssertValid('Float',SJSONFloat);
  AssertValid('Boolean',SJSONBool);
  AssertValid('Boolean',SJSONBoolFalse);
  AssertValid('Null',SJSONNull);
  AssertValid('Array',SJSONArray1);
  AssertValid('Array3',SJSONArray3);
  AssertValid('Object',SJSONObject1);
end;

procedure TTestSchemaValidator.TestNone;
begin
  Schema.MatchType:=smNone;
  AssertInvalid('String',SJSONString1);
  AssertInvalid('Integer',SJSONInteger);
  AssertInvalid('Float',SJSONFloat);
  AssertInvalid('Boolean',SJSONBool);
  AssertInvalid('Null',SJSONNull);
  AssertInvalid('Array',SJSONArray2);
  AssertInvalid('Object',SJSONObject2);
end;

procedure TTestSchemaValidator.TestTypeString;
begin
  Schema.Validations.Types:=[sstString];
  AssertValid('String',SJSONString1);
  AssertInvalid('Integer',SJSONInteger);
  AssertInvalid('Float',SJSONFloat);
  AssertInvalid('Boolean',SJSONBool);
  AssertInvalid('Null',SJSONNull);
  AssertInvalid('Array',SJSONArray2);
  AssertInvalid('Object',SJSONObject2);
end;

procedure TTestSchemaValidator.TestTypeInteger;
begin
  Schema.Validations.Types:=[sstInteger];
  Assertvalid('Integer',SJSONInteger);
  AssertInValid('String',SJSONString1);
  AssertInvalid('Float',SJSONFloat);
  AssertInvalid('Boolean',SJSONBool);
  AssertInvalid('Null',SJSONNull);
  AssertInvalid('Array',SJSONArray2);
  AssertInvalid('Object',SJSONObject2);
end;

procedure TTestSchemaValidator.TestTypeBoolean;
begin
  Schema.Validations.Types:=[sstBoolean];
  AssertValid('Boolean',SJSONBool);
  AssertValid('False Boolean',SJSONBoolFalse);
  AssertInvalid('Integer',SJSONInteger);
  AssertInValid('String',SJSONString1);
  AssertInvalid('Float',SJSONFloat);
  AssertInvalid('Null',SJSONNull);
  AssertInvalid('Array',SJSONArray2);
  AssertInvalid('Object',SJSONObject2);
end;

procedure TTestSchemaValidator.TestTypeNumber;
begin
  Schema.Validations.Types:=[sstNumber];
  AssertValid('Integer',SJSONInteger);
  AssertValid('Float',SJSONFloat);
  AssertInvalid('Boolean',SJSONBool);
  AssertInValid('String',SJSONString1);
  AssertInvalid('Null',SJSONNull);
  AssertInvalid('Array',SJSONArray2);
  AssertInvalid('Object',SJSONObject2);
end;

procedure TTestSchemaValidator.TestTypeNull;
begin
  Schema.Validations.Types:=[sstNull];
  AssertValid('Null',SJSONNull);
  AssertInvalid('Integer',SJSONInteger);
  AssertInvalid('Float',SJSONFloat);
  AssertInvalid('Boolean',SJSONBool);
  AssertInValid('String',SJSONString1);
  AssertInvalid('Array',SJSONArray2);
  AssertInvalid('Object',SJSONObject2);
end;

procedure TTestSchemaValidator.TestTypeObject;
begin
  Schema.Validations.Types:=[sstObject];
  AssertValid('Object',SJSONObject2);
  AssertValid('Object 1',SJSONObject1);
  AssertInvalid('Null',SJSONNull);
  AssertInvalid('Integer',SJSONInteger);
  AssertInvalid('Float',SJSONFloat);
  AssertInvalid('Boolean',SJSONBool);
  AssertInValid('String',SJSONString1);
  AssertInvalid('Array',SJSONArray2);
end;

procedure TTestSchemaValidator.TestTypeArray;

begin
  Schema.Validations.Types:=[sstArray];
  AssertValid('Array 1',SJSONArray1);
  AssertValid('Array 2',SJSONArray2);
  AssertInvalid('Object',SJSONObject1);
  AssertInvalid('Null',SJSONNull);
  AssertInvalid('Integer',SJSONInteger);
  AssertInvalid('Float',SJSONFloat);
  AssertInvalid('Boolean',SJSONBool);
  AssertInValid('String',SJSONString1);
end;

procedure TTestSchemaValidator.TestTypes;
begin
  Schema.Validations.Types:=[sstArray,sstObject];
  AssertValid('Array1',SJSONArray1);
  Assertvalid('Object',SJSONObject1);
end;

procedure TTestSchemaValidator.TestConstString;
begin
  Schema.Validations.constValue:=TJSONString.Create('foo');
  AssertValid('Same String',SJSONString1);
  AssertInValid('Different String',SJSONString2);
  AssertInValid('Different type','1');
end;

procedure TTestSchemaValidator.TestConstBoolean;
begin
  Schema.Validations.constValue:=TJSONBoolean.Create(true);
  AssertValid('Same value',SJSONBool);
  AssertInValid('Different value',SJSONBoolFalse);
  AssertInValid('Different type','1');
end;

procedure TTestSchemaValidator.TestConstInteger;
begin
  Schema.Validations.constValue:=TJSONBoolean.Create(true);
  AssertValid('Same value',SJSONBool);
  AssertInValid('Different value',SJSONBoolFalse);
  AssertInValid('Different type','1');
  AssertInValid('String with correct value','"true"');
end;

procedure TTestSchemaValidator.TestConstArray;
begin
  Schema.Validations.constValue:=TJSONArray.Create([1,2,3]);
  AssertValid('Same value','[1,2,3]');
  AssertInValid('Different value','[1,3,2]');
  AssertInValid('Different type','1');
  AssertInValid('String with correct value','"[1,2,3]"');
end;

procedure TTestSchemaValidator.TestConstObject;
begin
  Schema.Validations.constValue:=TJSONObject.Create(['one',1,'two',2,'three',3]);
  AssertValid('Same value',Schema.Validations.constValue.AsJson);
  AssertInValid('Different value','{"one":1,"two":3,"three":2}');
  AssertInValid('Different type','1');
  AssertInValid('String with correct value','"{\"one\":1,\"two\":3,\"three\":2}"');
end;

procedure TTestSchemaValidator.TestNumericMinimum;
begin
  Schema.Validations.Types:=[sstNumber];
  Schema.Validations.Minimum:=1;
  AssertValid('OK',SJSONFloat);
  AssertInValid('NOK','0.5');
  AssertValid('Limit OK','1');
end;

procedure TTestSchemaValidator.TestNumericExclusiveMinimum;
begin
  Schema.Validations.Types:=[sstNumber];
  Schema.Validations.ExclusiveMinimum:=1;
  AssertValid('OK',SJSONFloat);
  AssertInValid('NOK','0.5');
  AssertInValid('Limit NOK','1');
end;

procedure TTestSchemaValidator.TestNumericMaximum;
begin
  Schema.Validations.Types:=[sstNumber];
  Schema.Validations.Maximum:=10;
  AssertValid('OK',SJSONFloat);
  AssertInValid('NOK','15');
  AssertValid('Limit OK','10');
end;

procedure TTestSchemaValidator.TestNumericExclusiveMaximum;
begin
  Schema.Validations.Types:=[sstNumber];
  Schema.Validations.ExclusiveMaximum:=10;
  AssertValid('OK',SJSONFloat);
  AssertInValid('NOK','15');
  AssertInValid('Limit OK','10');
end;

procedure TTestSchemaValidator.TestNumericMultipleOf;
begin
  Schema.Validations.Types:=[sstNumber];
  Schema.Validations.MultipleOf:=10;
  AssertValid('OK','100');
  AssertInValid('NOK','15');
  AssertValid('Limit OK','10');
  AssertValid('0','0');
  AssertValid('Float integer','10.000');
end;

procedure TTestSchemaValidator.TestStringMinLength;
begin
  Schema.Validations.Types:=[sstString];
  Schema.Validations.MinLength:=10;
  AssertValid('Limit OK','"0123456789"');
  AssertInValid('NOK','"123456789"');
  AssertValid('OK','"01234567890"');
end;

procedure TTestSchemaValidator.TestStringMaxLength;
begin
  Schema.Validations.Types:=[sstString];
  Schema.Validations.MaxLength:=10;
  AssertValid('Limit OK','"0123456789"');
  AssertInValid('NOK','"01234567890"');
  AssertValid('OK','"123456789"');
end;

procedure TTestSchemaValidator.TestStringPattern;
begin
  Schema.Validations.Types:=[sstString];
  Schema.Validations.Pattern:=SEmailPattern;
  AssertValid('Email','"michael@freepascal.org"');
  AssertInValid('Email 2','"michael@freepascal"');
end;

procedure TTestSchemaValidator.TestEnum;
begin
  Schema.Validations.Enum:=TJSONArray.Create([True,'something']);
  AssertValid('Boolean','true');
  AssertValid('String','"something"');
  AssertInValid('String with boolean','"true"');
  AssertInValid('Numerical','123');
end;

procedure TTestSchemaValidator.TestArrayMinItems;
begin
  Schema.Validations.Types:=[sstArray];
  Schema.Validations.MinItems:=2;
  AssertValid('2',SJSONArray1a);
  AssertValid('2a',SJSONArray2);
  AssertValid('3',SJSONArray2);
  AssertInValid('1',SJSONArray1);
end;

procedure TTestSchemaValidator.TestArrayMaxItems;
begin
  Schema.Validations.Types:=[sstArray];
  Schema.Validations.MaxItems:=2;
  AssertValid('1',SJSONArray1);
  AssertValid('2',SJSONArray1a);
  AssertValid('2a',SJSONArray2);
  AssertInValid('3',SJSONArray3);
end;

procedure TTestSchemaValidator.TestArrayContains;
begin
  Schema.Validations.Types:=[sstArray];
  Schema.Contains.Validations.Types:=[sstNull];
  AssertValid('1',SJSONArrayNull);
end;

procedure TTestSchemaValidator.TestArrayMinContains;
begin
  Schema.Validations.Types:=[sstArray];
  Schema.Validations.MinContains:=2;
  Schema.Contains.Validations.Types:=[sstNull];
  AssertValid('2',SJSONArray2Nulls);
  AssertValid('3',SJSONArray3Nulls);
  AssertInValid('1',SJSONArrayNull);

end;

procedure TTestSchemaValidator.TestArrayMaxContains;
begin
  Schema.Validations.Types:=[sstArray];
  Schema.Validations.MaxContains:=2;
  Schema.Contains.Validations.Types:=[sstNull];
  AssertValid('2',SJSONArray2Nulls);
  AssertValid('1',SJSONArrayNull);
  AssertInValid('3',SJSONArray3Nulls);
end;

function TTestSchemaValidator.AddPrefixItem(aType : TSchemaSimpleType) : TJSONSchema;

begin
  Result:=Schema.CreateChildSchema;
  Result.Validations.Types:=[aType];
  Schema.PrefixItems.Add(Result);
end;

procedure TTestSchemaValidator.TestArrayPrefixItems;

begin
  Schema.Validations.Types:=[sstArray];
  AddPrefixItem(sstString);
  AddPrefixItem(sstInteger);
  AssertValid('Less elements OK',SJSONArray1);
  AssertValid('Exact elements OK',SJSONArray2);
  AssertValid('More elements OK',SJSONArrayNull);
  AssertInValid('2nd element not OK',SJSONArray1a);
end;

procedure TTestSchemaValidator.TestArrayItems;

var
  SS : TJSONSchema;

begin
  Schema.Validations.Types:=[sstArray];
  SS:=Schema.CreateChildSchema;
  SS.Validations.Types:=[sstNull];
  Schema.Items.Add(SS);
  AssertValid('Empty OK',SJSONArrayEmpty);
  AssertValid('One OK',SJSONArrayOnlyNull1);
  AssertValid('Two OK',SJSONArrayOnlyNull2);
  AssertValid('Three OK',SJSONArrayOnlyNull3);
  AssertInValid('None NOK',SJSONArray1a);
  AssertInValid('One with others NOK',SJSONArrayNull);

end;

procedure TTestSchemaValidator.TestArrayItemsPrefixItems;
var
  SS : TJSONSchema;

begin
  Schema.Validations.Types:=[sstArray];
  AddPrefixItem(sstString);
  AddPrefixItem(sstInteger);
  SS:=Schema.CreateChildSchema;
  SS.Validations.Types:=[sstNull];
  Schema.Items.Add(SS);
  AssertValid('Empty OK',SJSONArrayEmpty);
  AssertValid('Less elements OK',SJSONArray1);
  AssertValid('Exact elements OK',SJSONArray2);
  AssertValid('More Prefix elements OK',SJSONArrayNull);
  AssertInValid('Has some but then again not',SJSONArray2NullsA);
  AssertInValid('Immediate NOK',SJSONArray3);
  AssertInValid('Two OK',SJSONArrayOnlyNull2);
  AssertInValid('Three OK',SJSONArrayOnlyNull3);
  AssertInValid('One OK',SJSONArrayOnlyNull1);
  AssertInValid('None NOK',SJSONArray1a);
end;

procedure TTestSchemaValidator.TestArrayUniqueItems;
begin
  Schema.Validations.Types:=[sstArray];
  Schema.Validations.UniqueItems:=True;
  AssertValid('Empty OK',SJSONArrayEmpty);
  AssertValid('One element OK',SJSONArrayOnlyNull1);
  AssertValid('Different elements OK',SJSONArray3);
  AssertInValid('2 elements OK',SJSONArrayOnlyNull2);
  AssertInValid('3 elements OK',SJSONArrayOnlyNull3);
end;

procedure TTestSchemaValidator.TestObjectMinProperties;
begin
  Schema.Validations.Types:=[sstObject];
  Schema.Validations.MinProperties:=1;
  AssertValid('1 ok',SJSONObject1);
  AssertValid('2 ok',SJSONObject2);
  AssertValid('3 ok',SJSONObject3);
  AssertInvalid('0 not ok',SJSONObjectEmpty);
  Schema.Validations.MinProperties:=3;
  AssertInValid('Min 3, 2 not ok',SJSONObject2);
end;

procedure TTestSchemaValidator.TestObjectMaxProperties;
begin
  Schema.Validations.Types:=[sstObject];
  Schema.Validations.MaxProperties:=1;
  Assertvalid('0 not ok',SJSONObjectEmpty);
  AssertValid('1 ok',SJSONObject1);
  AssertInValid('2 not ok',SJSONObject2);
  AssertInValid('3 not ok',SJSONObject3);
  Schema.Validations.MaxProperties:=2;
  AssertInValid('Max 2, 3 not ok',SJSONObject3);
end;

procedure TTestSchemaValidator.TestObjectRequired;
begin
  Schema.Validations.Types:=[sstObject];
  Schema.Validations.Required.Add('one');
  AssertValid('1 ok',SJSONObject1);
  AssertValid('2 ok',SJSONObject2);
  AssertInValid('0 nok',SJSONObjectEmpty);
  Schema.Validations.Required.Add('two');
  AssertValid('2 ok',SJSONObject2);
  AssertValid('3 ok',SJSONObject3);
  AssertInValid('1 ok',SJSONObject1);
end;

procedure TTestSchemaValidator.TestObjectDependentRequired;
begin
  Schema.Validations.Types:=[sstObject];
  Schema.Validations.DependentRequired.AddDependent('one').Required.Add('two');
  AssertValid('Empty ok',SJSONObjectEmpty);
  AssertValid('Req ok',SJSONObject2);
  AssertValid('Extra ok',SJSONObject3);
  AssertInvalid('Missing not ok',SJSONObject1);
  Schema.Validations.DependentRequired.AddDependent('two').Required.Add('count');
  AssertValid('Extra ok',SJSONObject3);
  AssertInValid('Req missin nok',SJSONObject2);
end;

procedure TTestSchemaValidator.TestObjectProperties;
var
  SS : TJSONSchema;
begin
  Schema.Validations.Types:=[sstObject];
  SS:=Schema.CreateChildSchema('one');
  SS.Validations.types:=[sstString];
  Schema.Properties.Add(SS);
  SS:=Schema.CreateChildSchema('two');
  SS.Validations.types:=[sstString];
  Schema.Properties.Add(SS);
end;

procedure TTestSchemaValidator.TestIfThen;
begin
  Schema.IfSchema.Validations.Types:=[sstString];
  Schema.ThenSchema.Validations.constValue:=TJSONString.Create('something');
  AssertValid('Correct then','"something"');
  AssertValid('no else OK','true');
  AssertInValid('Incorrect then','"solo"');
end;

procedure TTestSchemaValidator.TestIfElse;

begin
  Schema.IfSchema.Validations.Types:=[sstString];
  Schema.ElseSchema.Validations.constValue:=TJSONIntegerNumber.Create(12);
  AssertValid('No then OK','"something"');
  AssertValid('Correct else','12');
  AssertInValid('Incorrect else','24');
end;

procedure TTestSchemaValidator.TestAnyOf;
var
  SS : TJSONSchema;
begin
  SS:=Schema.CreateChildSchema;
  SS.Validations.Types:=[sstString];
  Schema.AnyOf.Add(SS);
  SS:=Schema.CreateChildSchema;
  SS.Validations.Types:=[sstNumber];
  Schema.AnyOf.Add(SS);
  AssertValid('String ','"something"');
  AssertValid('Number','12');
  AssertInValid('Boolean','false');
end;

procedure TTestSchemaValidator.TestAllOf;
var
  SS : TJSONSchema;
begin
  SS:=Schema.CreateChildSchema;
  SS.Validations.Types:=[sstString];
  Schema.AllOf.Add(SS);
  SS:=Schema.CreateChildSchema;
  SS.Validations.constValue:=TJSONString.Create('something');
  Schema.AllOf.Add(SS);
  AssertValid('String ','"something"');
  AssertInvalid('String ','"else"');
  AssertInValid('Number','12');
  AssertInValid('Boolean','false');
end;

procedure TTestSchemaValidator.TestOneOf;
var
  SS : TJSONSchema;
begin
  SS:=Schema.CreateChildSchema;
  SS.Validations.Types:=[sstString];
  Schema.OneOf.Add(SS);
  SS:=Schema.CreateChildSchema;
  SS.Validations.constValue:=TJSONString.Create('something');
  Schema.OneOf.Add(SS);
  AssertValid('Different String ','"else"'); //
  AssertInValid('String ','"something"');
  AssertInValid('Number','12');
  AssertInValid('Boolean','false');
end;

procedure TTestSchemaValidator.TestNot;
begin
  Schema.NotSchema.Validations.Types:=[sstString];
  AssertInValid('String not OK','"something"');
  AssertValid('Number Correct','12');
  AssertValid('Boolean Correct','false');
end;

procedure TTestSchemaValidator.TestRef;
begin
  Schema.Validations.Types:=[sstObject];
  Schema.Properties.Add('productId').Validations.Types:=[sstInteger];
  Schema.Properties.Add('name').Ref:='#/$defs/string';
  with Schema.Defs.Add('string') do
    begin
    id:='string';
    Validations.types:=[sstString];
    end;
  AssertValid('Correct ref','{ "productId": 123, "name" : "Widget" }');
end;



procedure TTestSchemaValidator.AssertValid(const Msg: String; aJSON: TJSONData);
begin
  FValidator.Reset;
  AssertTrue(Msg,FValidator.ValidateJSON(aJSON,Schema));
end;

procedure TTestSchemaValidator.TestAdditionalPropertiesDeclared;
begin
  SetSchemaJSON('{"properties":{"a":{}},"additionalProperties":false}');
  AssertValid('Declared key','{"a":1}');
end;

procedure TTestSchemaValidator.TestAdditionalPropertiesExtra;
begin
  SetSchemaJSON('{"properties":{"a":{}},"additionalProperties":{"type":"string"}}');
  AssertValid('Extra key of the right type','{"a":1,"b":"x"}');
  AssertInValid('Extra key of the wrong type','{"b":1}');
  AssertInValid('Key differing in case is an extra key','{"A":1}');
end;

procedure TTestSchemaValidator.TestEarlierErrorIsKept;
begin
  SetSchemaJSON('{"properties":{"a":{"type":"string"},"b":{"type":"string"}}}');
  AssertInValid('Error before a valid property','{"a":1,"b":"x"}');
end;

procedure TTestSchemaValidator.TestRefTargetIsChecked;
begin
  SetSchemaJSON('{"$defs":{"s":{"type":"string"}},"$ref":"#/$defs/s"}');
  AssertValid('String','"x"');
  AssertInValid('Number','1');
end;

procedure TTestSchemaValidator.TestRefInProperty;
begin
  SetSchemaJSON('{"definitions":{"s":{"type":"string"}},"properties":{"a":{"$ref":"#/definitions/s"}}}');
  AssertValid('String','{"a":"x"}');
  AssertInValid('Number','{"a":1}');
end;

procedure TTestSchemaValidator.TestRefNestedDefinitions;
begin
  SetSchemaJSON('{"definitions":{"o":{"properties":{"s":{"type":"string"}}}},"$ref":"#/definitions/o/properties/s"}');
  AssertInValid('Number','1');
  AssertValid('String','"x"');
end;

procedure TTestSchemaValidator.TestMinContainsReader;
begin
  SetSchemaJSON('{"contains":{"const":1},"minContains":2}');
  AssertValid('Two matches','[1,1]');
  AssertInValid('One match','[1]');
end;

procedure TTestSchemaValidator.TestMinContainsLoader;

var
  Loader : TJsonSchemaLoader;
  Data : TJSONData;

begin
  Loader:=Nil;
  Data:=GetJSON('{"contains":{"const":1},"minContains":2}');
  try
    Loader:=TJsonSchemaLoader.Create(Nil);
    Loader.ReadFromJSON(Schema,Data);
  finally
    Loader.Free;
    Data.Free;
  end;
  AssertValid('Two matches','[1,1]');
  AssertInValid('One match','[1]');
end;

procedure TTestSchemaValidator.TestMessagesOfRefInPrefixItems;
begin
  // Several messages are moved from one list to another here.
  SetSchemaJSON('{"$defs":{"o":{"type":"object"}},"prefixItems":[{"$ref":"#/$defs/o"},{"$ref":"#/$defs/o"}]}');
  AssertValid('Two objects','[{},{}]');
  AssertInValid('Second is a number','[{},1]');
end;

procedure TTestSchemaValidator.TestUnevaluatedProperties;
begin
  SetSchemaJSON('{"properties":{"a":{}},"unevaluatedProperties":false}');
  AssertValid('{"a":1}','{"a":1}');
  AssertInValid('{"a":1,"b":2}','{"a":1,"b":2}');
end;

procedure TTestSchemaValidator.TestUnevaluatedPropertiesSeeAllOf;
begin
  SetSchemaJSON('{"allOf":[{"properties":{"a":{}}}],"unevaluatedProperties":false}');
  AssertValid('{"a":1}','{"a":1}');
  AssertInValid('{"a":1,"b":2}','{"a":1,"b":2}');
end;

procedure TTestSchemaValidator.TestUnevaluatedPropertiesIgnoreFailedBranch;
begin
  SetSchemaJSON('{"anyOf":[{"properties":{"a":{"type":"string"}}},{"properties":{"b":{}}}],"unevaluatedProperties":false}');
  AssertValid('{"b":1}','{"b":1}');
  AssertInValid('{"a":1,"b":2}','{"a":1,"b":2}');
end;

procedure TTestSchemaValidator.TestUnevaluatedPropertiesSeeIfWithoutThen;
begin
  SetSchemaJSON('{"if":{"properties":{"a":{}}},"unevaluatedProperties":false}');
  AssertValid('{"a":1}','{"a":1}');
  AssertInValid('{"b":1}','{"b":1}');
end;

procedure TTestSchemaValidator.TestUnevaluatedPropertiesIgnoreNot;
begin
  SetSchemaJSON('{"not":{"not":{"properties":{"a":{}}}},"unevaluatedProperties":false}');
  AssertValid('{}','{}');
  AssertInValid('{"a":1}','{"a":1}');
end;

procedure TTestSchemaValidator.TestUnevaluatedItems;
begin
  SetSchemaJSON('{"prefixItems":[{}],"unevaluatedItems":false}');
  AssertValid('[1]','[1]');
  AssertInValid('[1,2]','[1,2]');
end;

procedure TTestSchemaValidator.TestUnevaluatedItemsSeeContains;
begin
  SetSchemaJSON('{"contains":{"const":1},"unevaluatedItems":false}');
  AssertValid('[1,1]','[1,1]');
  AssertInValid('[1,2]','[1,2]');
end;

procedure TTestSchemaValidator.TestDependentSchemasOnObject;
begin
  SetSchemaJSON('{"dependentSchemas":{"a":{"required":["b"]}}}');
  AssertValid('Both','{"a":1,"b":2}');
  AssertValid('No trigger','{"c":1}');
  AssertInValid('Required by a','{"a":1}');
end;

procedure TTestSchemaValidator.TestTupleItems;
begin
  SetSchemaJSON('{"items":[{"type":"string"},{"type":"number"}]}');
  AssertValid('Each position its own schema','["a",1,true]');
  AssertValid('Shorter than the tuple','["a"]');
  AssertInValid('Swapped','[1,"a"]');
end;

procedure TTestSchemaValidator.TestItemsArrayOfOne;
begin
  SetSchemaJSON('{"items":[{"type":"string"}]}');
  AssertValid('Only the first item is constrained','["a",1]');
  AssertInValid('First item','[1]');
end;

procedure TTestSchemaValidator.TestAdditionalItems;
begin
  SetSchemaJSON('{"additionalItems":false,"items":[{"type":"string"}]}');
  AssertValid('Tuple only','["a"]');
  AssertInValid('One more','["a","b"]');
end;

procedure TTestSchemaValidator.TestAdditionalItemsWithoutTuple;
begin
  SetSchemaJSON('{"items":{"type":"string"},"additionalItems":{"type":"number"}}');
  AssertValid('additionalItems is ignored','["a","b"]');
end;

procedure TTestSchemaValidator.TestTupleItemsLoader;

var
  Loader : TJsonSchemaLoader;
  Data : TJSONData;

begin
  Loader:=Nil;
  Data:=GetJSON('{"items":[{"type":"string"}],"additionalItems":{"type":"number"}}');
  try
    Loader:=TJsonSchemaLoader.Create(Nil);
    Loader.ReadFromJSON(Schema,Data);
  finally
    Loader.Free;
    Data.Free;
  end;
  AssertValid('String then numbers','["a",1,2]');
  AssertInValid('String among the rest','["a","b"]');
end;

procedure TTestSchemaValidator.TestTupleItemsWriter;

const
  Source = '{"items":[{"type":"string"}],"additionalItems":false,"allOf":[{"type":"array"},{"maxItems":1}]}';

var
  Writer : TJSONSchemaWriterJSON;
  Data : TJSONData;

begin
  SetSchemaJSON(Source);
  Writer:=Nil;
  Data:=Nil;
  try
    Writer:=TJSONSchemaWriterJSON.Create(Nil);
    Data:=Writer.WriteSchema(Schema);
    FreeAndNil(FSchema);
    FSchema:=TJSONSchema.Create;
    SetSchemaJSON(Data.AsJSON);
  finally
    Data.Free;
    Writer.Free;
  end;
  AssertValid('One string','["a"]');
  AssertInValid('Two elements','["a","b"]');
  AssertInValid('Not a string','[1]');
end;

procedure TTestSchemaValidator.TestRefToListElement;
begin
  SetSchemaJSON('{"items":[{"type":"integer"},{"$ref":"#/items/0"}]}');
  AssertValid('Two numbers','[1,2]');
  AssertInValid('Second is a string','[1,"a"]');
end;

procedure TTestSchemaValidator.TestRefSiblingsInDraft7;
begin
  // Up to draft-07, keywords next to $ref are ignored.
  SetSchemaJSON('{"$schema":"http://json-schema.org/draft-07/schema#","definitions":{"a":{"type":"array"}},'+
                '"properties":{"x":{"$ref":"#/definitions/a","maxItems":1}}}');
  AssertValid('maxItems is ignored','{"x":[1,2]}');
  AssertInValid('The reference still applies','{"x":1}');
end;

procedure TTestSchemaValidator.TestDefaultSchema;
begin
  SetSchemaJSON('{"definitions":{"a":{"type":"array"}},"$ref":"#/definitions/a","maxItems":1}');
  AssertInValid('Keywords next to $ref apply','[1,2]');
  FValidator.DefaultSchema:='http://json-schema.org/draft-07/schema#';
  AssertValid('Unless the draft says otherwise','[1,2]');
end;

procedure TTestSchemaValidator.TestContainsNotEvaluatingIn201909;
begin
  SetSchemaJSON('{"$schema":"https://json-schema.org/draft/2019-09/schema","contains":{"const":1},"unevaluatedItems":false}');
  AssertInValid('contains does not evaluate items','[1]');
end;

// A tree of which the outer document can restrict every node.
const
  STree = '"$defs":{"tree":{"$id":"tree.json","$recursiveAnchor":true,"type":"object",'+
          '"additionalProperties":{"$recursiveRef":"#"}}},"$ref":"#/$defs/tree","maxProperties":1}';

procedure TTestSchemaValidator.TestRecursiveRef;
begin
  SetSchemaJSON('{"$recursiveAnchor":true,'+STree);
  AssertValid('One member at each level','{"a":{"b":{}}}');
  AssertInValid('Two members in a child','{"a":{"b":{},"c":{}}}');
  AssertInValid('A child that is no object','{"a":1}');
end;

procedure TTestSchemaValidator.TestRecursiveRefWithoutAnchor;
begin
  SetSchemaJSON('{'+STree);
  AssertValid('The outer restriction is for the root only','{"a":{"b":{},"c":{}}}');
  AssertInValid('A child that is no object','{"a":1}');
end;

procedure TTestSchemaValidator.AssertFirstError(const aJSON, aPath: String; aKeyword: TJSONSchemaKeyword);

var
  Data : TJSONData;
  I : Integer;

begin
  Data:=GetJSON(aJSON);
  try
    FValidator.Reset;
    AssertFalse('Invalid',FValidator.ValidateJSON(Data,Schema));
    I:=0;
    While FValidator.Messages[I].MessageType<>vmtError do
      Inc(I);
    AssertEquals('Path',aPath,FValidator.Messages[I].Path);
    AssertEquals('Keyword',aKeyword.AsString,FValidator.Messages[I].Keyword.AsString);
  finally
    Data.Free;
  end;
end;

procedure TTestSchemaValidator.TestErrorInAllOf;
begin
  SetSchemaJSON('{"allOf":[{"type":"object"},{"properties":{"a":{"maximum":2}}}]}');
  AssertFirstError('{"a":9}','a',jskMaximum);
end;

procedure TTestSchemaValidator.TestErrorInClosestAnyOfBranch;
begin
  SetSchemaJSON('{"anyOf":[{"type":"string"},{"type":"object","properties":{"a":{"maximum":2}}}]}');
  AssertFirstError('{"a":9}','a',jskMaximum);
end;

procedure TTestSchemaValidator.TestErrorInOneOfBranch;
begin
  SetSchemaJSON('{"oneOf":[{"required":["x","y"],"properties":{"a":{}}},{"properties":{"a":{"maximum":2}}}]}');
  AssertFirstError('{"a":9}','a',jskMaximum);
end;

procedure TTestSchemaValidator.TestErrorInItems;
begin
  SetSchemaJSON('{"properties":{"l":{"items":{"type":"string"}}}}');
  AssertFirstError('{"l":["x",1]}','l.1',jskType);
end;

procedure TTestSchemaValidator.TestErrorForForbiddenProperty;
begin
  SetSchemaJSON('{"properties":{"a":{}},"additionalProperties":false}');
  AssertFirstError('{"a":1,"b":2}','b',jskAdditionalProperties);
end;

procedure TTestSchemaValidator.AssertInvalidJSON(const aSchema, aValid, aInvalid: String);
begin
  // The reader adds to what the schema holds already.
  FreeAndNil(FSchema);
  FSchema:=TJSONSchema.Create;
  SetSchemaJSON(aSchema);
  AssertValid(aSchema+' should accept '+aValid,aValid);
  AssertInValid(aSchema+' should reject '+aInvalid,aInvalid);
end;

procedure TTestSchemaValidator.ResolveRemote(Sender: TObject; const aRef: String; var aSchema: TJSONSchema);
begin
  if aRef='http://example.com/other.json' then
    aSchema:=FRemote;
end;

procedure TTestSchemaValidator.TestUnresolvedRefFails;
begin
  SetSchemaJSON('{"$ref":"#/$defs/nope"}');
  AssertInValid('nothing to check against','1');
end;

procedure TTestSchemaValidator.TestUnresolvedRefUnderNotFails;
begin
  SetSchemaJSON('{"not":{"$ref":"#/$defs/nope"}}');
  AssertInValid('not must not hide it','1');
end;

procedure TTestSchemaValidator.TestIgnoreUnresolvedRefs;

var
  Data : TJSONData;

begin
  FValidator.IgnoreUnresolvedRefs:=True;
  SetSchemaJSON('{"properties":{"a":{"$ref":"#/$defs/nope"},"b":{"type":"integer"}}}');
  AssertValid('nothing is checked at the reference','{"a":1,"b":2}');
  AssertInValid('the rest still is','{"a":1,"b":"x"}');
  // It is still reported.
  Data:=GetJSON('{"a":1}');
  try
    AssertTrue('Valid',FValidator.ValidateJSON(Data,Schema));
    AssertEquals('Errors',0,FValidator.Messages.ErrorCount);
    AssertEquals('Messages',1,FValidator.Messages.Count);
    AssertTrue('Warning',FValidator.Messages[0].MessageType=vmtWarning);
  finally
    Data.Free;
  end;
end;

procedure TTestSchemaValidator.TestRefRelativeToId;
begin
  AssertInvalidJSON('{"$id":"http://example.com/a/root.json","$ref":"item.json",'
    +'"$defs":{"i":{"$id":"item.json","type":"integer"}}}','1','"x"');
end;

procedure TTestSchemaValidator.TestRefWithEscapedPointer;
begin
  AssertInvalidJSON('{"$ref":"#/$defs/a~1b%25","$defs":{"a/b%":{"type":"integer"}}}','1','"x"');
end;

procedure TTestSchemaValidator.TestRefIntoSingleItems;
begin
  AssertInvalidJSON('{"$ref":"#/$defs/list/items","$defs":{"list":{"items":{"type":"integer"}}}}','1','"x"');
end;

procedure TTestSchemaValidator.TestRefResolvedByHandler;

var
  Remote : TJSONSchema;
  Loader : TJSONSchemaLoader;
  Data : TJSONData;

begin
  Loader:=Nil;
  Data:=Nil;
  Remote:=TJSONSchema.Create;
  try
    Data:=GetJSON('{"$defs":{"n":{"type":"integer"}}}');
    Loader:=TJSONSchemaLoader.Create(Nil);
    Loader.ReadFromJSON(Remote,Data);
    FRemote:=Remote;
    FValidator.OnResolveSchemaURI:=@ResolveRemote;
    AssertInvalidJSON('{"$id":"http://example.com/root.json","$ref":"other.json#/$defs/n"}','1','"x"');
  finally
    FRemote:=Nil;
    Data.Free;
    Loader.Free;
    Remote.Free;
  end;
end;

procedure TTestSchemaValidator.TestDynamicRef;
begin
  // The list says its elements are "whatever item means to the caller".
  AssertInvalidJSON('{"$id":"http://example.com/strings","$ref":"list",'
    +'"$defs":{"s":{"$dynamicAnchor":"item","type":"string"},'
    +'"list":{"$id":"list","type":"array","items":{"$dynamicRef":"#item"},'
    +'"$defs":{"any":{"$dynamicAnchor":"item"}}}}}','["a"]','[1]');
end;

procedure TTestSchemaValidator.TestDependenciesDraft7;
begin
  SetSchemaJSON('{"$schema":"http://json-schema.org/draft-07/schema#",'
    +'"dependencies":{"a":["b"],"c":{"required":["d"]}}}');
  AssertValid('satisfied','{"a":1,"b":2,"c":3,"d":4}');
  AssertInValid('array form','{"a":1}');
  AssertInValid('schema form','{"c":1}');
end;

procedure TTestSchemaValidator.TestConstIgnoresKeyOrder;
begin
  AssertInvalidJSON('{"const":{"a":1,"b":[1.0]}}','{"b":[1],"a":1.0}','{"a":1,"b":[2]}');
end;

procedure TTestSchemaValidator.TestEnumComparesNumbers;
begin
  AssertInvalidJSON('{"enum":[1.0,[2],null]}','1','"1"');
end;

procedure TTestSchemaValidator.TestZeroLimits;
begin
  AssertInvalidJSON('{"maximum":0}','0','1');
  AssertInvalidJSON('{"minimum":0}','0','-1');
  AssertInvalidJSON('{"exclusiveMaximum":0}','-1','0');
  AssertInvalidJSON('{"exclusiveMinimum":0}','1','0');
  AssertInvalidJSON('{"maxLength":0}','""','"a"');
  AssertInvalidJSON('{"maxItems":0}','[]','[1]');
  AssertInvalidJSON('{"maxProperties":0}','{}','{"a":1}');
  AssertInvalidJSON('{"contains":{"type":"integer"},"maxContains":0,"minContains":0}','[]','[1]');
end;

procedure TTestSchemaValidator.TestElseWithoutThen;
begin
  AssertInvalidJSON('{"if":{"type":"integer"},"else":{"type":"string"}}','"a"','true');
end;

procedure TTestSchemaValidator.TestIntegerType;
begin
  AssertInvalidJSON('{"type":"integer"}','10000000000','1.5');
  AssertInvalidJSON('{"type":"integer"}','1.0','"1"');
  AssertInvalidJSON('{"not":{"type":["integer","boolean"]}}','"a"','true');
end;

procedure TTestSchemaValidator.TestStringLengthInCharacters;
begin
  // Two characters, four bytes.
  AssertInvalidJSON('{"maxLength":2}','"\u00e9\u00e9"','"abc"');
  AssertInvalidJSON('{"minLength":2}','"ab"','"\u00e9"');
end;

procedure TTestSchemaValidator.TestMultipleOfFraction;
begin
  AssertInvalidJSON('{"multipleOf":0.0001}','0.0075','0.00751');
  AssertInvalidJSON('{"multipleOf":2}','1000000000000000','1000000000000001');
  AssertInvalidJSON('{"multipleOf":0.5}','1.5','1e308');
end;

procedure TTestSchemaValidator.TestUniqueItemsIgnoresKeyOrder;
begin
  AssertInvalidJSON('{"uniqueItems":true}','[1,"1",true]','[{"a":1,"b":2},{"b":2,"a":1}]');
end;

procedure TTestSchemaValidator.TestEmptyEnum;
begin
  SetSchemaJSON('{"enum":[]}');
  AssertInValid('nothing is in an empty list','1');
end;

procedure TTestSchemaValidator.TestPatternCountsCharacters;
begin
  AssertInvalidJSON('{"pattern":"^.{2}$"}','"\u00e9\u00e9"','"\u00e9"');
  AssertInvalidJSON('{"patternProperties":{"^.$":{"type":"integer"}}}','{"\u00e9":1}','{"\u00e9":"x"}');
end;

procedure TTestSchemaValidator.TestPatternUnicodeCategories;
begin
  AssertInvalidJSON('{"pattern":"^\\p{Letter}+$"}','"a\u00e9\u044f"','"a1"');
  AssertInvalidJSON('{"pattern":"^\\p{Nd}+$"}','"1\u09ea"','"a"');
  AssertInvalidJSON('{"pattern":"^[\\p{Lu}_-]+$"}','"A_-"','"a"');
  AssertInvalidJSON('{"pattern":"^\\P{L}+$"}','"1-]"','"a"');
  // An escaped backslash is no category.
  AssertInvalidJSON('{"pattern":"^\\\\p$"}','"\\p"','"p"');
end;

procedure TTestSchemaValidator.TestMetaSchemaWithoutValidation;

var
  Meta : TJSONSchema;

begin
  Meta:=TJSONSchema.Create;
  try
    Meta.Vocabulary.AddVocabulary('https://json-schema.org/draft/2020-12/vocab/applicator').Enabled:=True;
    FRemote:=Meta;
    FValidator.OnResolveSchemaURI:=@ResolveRemote;
    SetSchemaJSON('{"$schema":"http://example.com/other.json","properties":{"a":false,"b":{"minimum":10}}}');
    AssertValid('minimum is not part of this dialect','{"b":1}');
    AssertInValid('applicators still are','{"a":1}');
  finally
    FRemote:=Nil;
    Meta.Free;
  end;
end;

initialization
  RegisterTest(TTestSchemaValidator);
end.

