{
    This file is part of the Free Pascal component library.
    Copyright (c) 2026 by Michael Van Canneyt
    member of the Free Pascal development team

    Database schema

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

unit Opf.Schema;

{$mode objfpc}{$H+}

interface

uses
{$IFDEF FPC_DOTTEDUNITS}
  System.Classes, System.SysUtils;
{$ELSE}
  Classes, SysUtils;
{$ENDIF}

Type

  TOPColumnInfo = record
    ColumnName: UTF8String;
    DataType: UTF8String;
    IsNullable: Boolean;
    DefaultValue: UTF8String;
    MaxLength: Integer;
    // Exact numerics; 0 when unknown
    NumericPrecision: Integer;
    NumericScale: Integer;
  end;
  TOPColumnInfoArray = array of TOPColumnInfo;

  TOPFKInfo = record
    ConstraintName: UTF8String;
    ColumnName: UTF8String;
    ReferencedTable: UTF8String;
    ReferencedColumn: UTF8String;
    OnDelete: UTF8String;
  end;
  TOPFKInfoArray = array of TOPFKInfo;

  TOPIndexInfo = record
    IndexName: UTF8String;
    Columns: array of UTF8String;
    IsUnique: Boolean;
  end;
  TOPIndexInfoArray = array of TOPIndexInfo;

  TOPTableInfo = record
    TableName: UTF8String;
    Columns: TOPColumnInfoArray;
    PrimaryKey: array of UTF8String;
    Indexes: TOPIndexInfoArray;
    ForeignKeys: TOPFKInfoArray;
  end;
  TOPTableInfoArray = array of TOPTableInfo;

  { TOPSchemaInfo }

  TOPSchemaInfo = class(TObject)
  public
    Tables: TOPTableInfoArray;
    // Position of the named table in Tables, -1 if not found
    function FindTable(const aName: UTF8String): Integer;
    // True when a table with this name exists
    function TableExists(const aName: UTF8String): Boolean;
  end;

  { Schema Diff Types }

  TSchemaDiffKind = (sdkAddTable, sdkDropTable, sdkAddColumn, sdkDropColumn,
    sdkAlterColumnType, sdkAlterColumnNullable, sdkAddIndex, sdkDropIndex,
    sdkAddForeignKey, sdkDropForeignKey, sdkAddJunctionTable);

  TOPSchemaDiffItem = record
    Kind: TSchemaDiffKind;
    TableName: UTF8String;
    ColumnName: UTF8String;
    Detail: UTF8String;
    // sdkAlterColumnType: the new type cannot hold every existing value
    // (shorter, less precise, or another type family)
    Narrowing: Boolean;
  end;
  TOPSchemaDiffArray = array of TOPSchemaDiffItem;

  { TOPSchemaDiff }

  { Compares the registered ORM model (desired state) with an introspected
    database schema (actual state) and produces a list of differences.
    aRegistry: TOPRegistry, aRelationRegistry: TOPRelationRegistry,
    aM2MRegistry: TOPManyToManyRegistry, aDDLBuilder: TOPDDLBuilder
    are passed as TObject to avoid circular unit dependencies. }

  TOPSchemaDiff = class(TObject)
  public
    // Lists the differences between the registered model and the actual database
    class function Compare(aRegistry: TObject; aRelationRegistry: TObject;
      aM2MRegistry: TObject; aActual: TOPSchemaInfo;
      aDDLBuilder: TObject): TOPSchemaDiffArray; overload;
    // aIgnoreTables: tables that are never reported (e.g. a custom migration tracking table)
    class function Compare(aRegistry: TObject; aRelationRegistry: TObject;
      aM2MRegistry: TObject; aActual: TOPSchemaInfo;
      aDDLBuilder: TObject; const aIgnoreTables: array of UTF8String): TOPSchemaDiffArray; overload;
  end;

implementation

uses
{$IFDEF FPC_DOTTEDUNITS}
  Data.Dict.Base,
{$ELSE}
  fpdatadict,
{$ENDIF}
  Opf.Registry, Opf.Relations, Opf.M2M, Opf.DDL, Opf.DataDict;

{ TOPSchemaInfo }

function TOPSchemaInfo.FindTable(const aName: UTF8String): Integer;

var
  I: Integer;
  NameUp: UTF8String;

begin
  NameUp:=UpperCase(aName);
  for I:=0 to High(Tables) do
    if UpperCase(Tables[I].TableName)=NameUp then
      Exit(I);
  Result:=-1;
end;


function TOPSchemaInfo.TableExists(const aName: UTF8String): Boolean;

begin
  Result:=FindTable(aName)>=0;
end;


{ TOPSchemaDiff }

class function TOPSchemaDiff.Compare(aRegistry: TObject; aRelationRegistry: TObject;
  aM2MRegistry: TObject; aActual: TOPSchemaInfo;
  aDDLBuilder: TObject): TOPSchemaDiffArray;

begin
  Result:=Compare(aRegistry, aRelationRegistry, aM2MRegistry, aActual, aDDLBuilder, []);
end;


class function TOPSchemaDiff.Compare(aRegistry: TObject; aRelationRegistry: TObject;
  aM2MRegistry: TObject; aActual: TOPSchemaInfo;
  aDDLBuilder: TObject; const aIgnoreTables: array of UTF8String): TOPSchemaDiffArray;

var
  lDDL: TOPDDLBuilder;
  lDesired, lCurrent: TFPDataDictionary;

begin
  lDDL:=TOPDDLBuilder(aDDLBuilder);
  if lDDL=nil then
    lDDL:=TOPDDLBuilder.Create(nil);
  lCurrent:=nil;
  lDesired:=TFPDataDictionary.Create;
  try
    lCurrent:=TFPDataDictionary.Create;
    RegistryToDatadict(lDesired, TOPRegistry(aRegistry), TOPRelationRegistry(aRelationRegistry),
      TOPManyToManyRegistry(aM2MRegistry), lDDL);
    if Assigned(aActual) then
      SchemaInfoToDatadict(aActual, lCurrent, lDDL.SQLDialect);
    Result:=DatadictSchemaDiff(lDesired, lCurrent, TOPRegistry(aRegistry), TOPManyToManyRegistry(aM2MRegistry), lDDL,
      aIgnoreTables);
  finally
    lCurrent.Free;
    lDesired.Free;
    if lDDL<>aDDLBuilder then
      lDDL.Free;
  end;
end;


end.
