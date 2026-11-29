{ Schema introspection with catalog queries per dialect, compared with the data dictionary import }
unit utc.opf.legacyintrospection;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, sqldb, Opf.Schema, Opf.Driver;

// The schema of aConnection read with the catalog queries of the drivers; Nil for a dialect without them
function LegacyIntrospectSchema(aConnection: TSQLConnection; aDialect: TSQLDialect): TOPSchemaInfo;

implementation

// The identifier between double quotes
function LegacyQuote(const aIdentifier: UTF8String): UTF8String;

begin
  Result:='"'+StringReplace(aIdentifier, '"', '""', [rfReplaceAll])+'"';
end;


function LegacyIntrospectSQLite(aConnection: TSQLConnection): TOPSchemaInfo;
var
  Q, Q2: TSQLQuery;
  Schema: TOPSchemaInfo;
  TableCount, ColCount, FKCount, IdxCount, IdxColCount: Integer;
  TableName, IdxName, Origin: UTF8String;
  I: Integer;
begin
  Schema:=TOPSchemaInfo.Create;
  try
    Q:=TSQLQuery.Create(nil);
    try
      Q.Database:=aConnection;
      Q.Transaction:=aConnection.Transaction;

      // Get all user tables
      // _ is a LIKE wildcard: escape it
      Q.SQL.Text:='SELECT name FROM sqlite_master WHERE type=''table'' '+
        'AND name NOT LIKE ''sqlite\_%'' ESCAPE ''\'' AND name NOT LIKE ''\_opf\_%'' ESCAPE ''\'' ORDER BY name';
      Q.Open;
      TableCount:=0;
      while not Q.EOF do
      begin
        SetLength(Schema.Tables, TableCount+1);
        Schema.Tables[TableCount].TableName:=Q.Fields[0].AsString;
        Schema.Tables[TableCount].Columns:=nil;
        Schema.Tables[TableCount].PrimaryKey:=nil;
        Schema.Tables[TableCount].Indexes:=nil;
        Schema.Tables[TableCount].ForeignKeys:=nil;
        Inc(TableCount);
        Q.Next;
      end;
      Q.Close;

      Q2:=TSQLQuery.Create(nil);
      try
        Q2.Database:=aConnection;
        Q2.Transaction:=aConnection.Transaction;

        for I:=0 to TableCount-1 do
        begin
          TableName:=Schema.Tables[I].TableName;

          // Columns + primary key via PRAGMA table_info
          Q2.SQL.Text:='PRAGMA table_info('+LegacyQuote(TableName)+')';
          Q2.Open;
          ColCount:=0;
          while not Q2.EOF do
          begin
            SetLength(Schema.Tables[I].Columns, ColCount+1);
            Schema.Tables[I].Columns[ColCount].ColumnName:=Q2.FieldByName('name').AsString;
            Schema.Tables[I].Columns[ColCount].DataType:=Q2.FieldByName('type').AsString;
            Schema.Tables[I].Columns[ColCount].IsNullable:=(Q2.FieldByName('notnull').AsInteger=0);
            Schema.Tables[I].Columns[ColCount].DefaultValue:=Q2.FieldByName('dflt_value').AsString;
            Schema.Tables[I].Columns[ColCount].MaxLength:=0;
            // Primary key detection
            if Q2.FieldByName('pk').AsInteger>0 then
            begin
              SetLength(Schema.Tables[I].PrimaryKey, Length(Schema.Tables[I].PrimaryKey)+1);
              Schema.Tables[I].PrimaryKey[High(Schema.Tables[I].PrimaryKey)]:=Q2.FieldByName('name').AsString;
            end;
            Inc(ColCount);
            Q2.Next;
          end;
          Q2.Close;

          // Foreign keys via PRAGMA foreign_key_list
          Q2.SQL.Text:='PRAGMA foreign_key_list('+LegacyQuote(TableName)+')';
          Q2.Open;
          FKCount:=0;
          while not Q2.EOF do
          begin
            SetLength(Schema.Tables[I].ForeignKeys, FKCount+1);
            Schema.Tables[I].ForeignKeys[FKCount].ConstraintName:=
              'fk_'+LowerCase(TableName)+'_'+LowerCase(Q2.FieldByName('table').AsString);
            Schema.Tables[I].ForeignKeys[FKCount].ColumnName:=Q2.FieldByName('from').AsString;
            Schema.Tables[I].ForeignKeys[FKCount].ReferencedTable:=Q2.FieldByName('table').AsString;
            Schema.Tables[I].ForeignKeys[FKCount].ReferencedColumn:=Q2.FieldByName('to').AsString;
            Schema.Tables[I].ForeignKeys[FKCount].OnDelete:=Q2.FieldByName('on_delete').AsString;
            Inc(FKCount);
            Q2.Next;
          end;
          Q2.Close;

          // Indexes via PRAGMA index_list + PRAGMA index_info
          Q2.SQL.Text:='PRAGMA index_list('+LegacyQuote(TableName)+')';
          Q2.Open;
          IdxCount:=0;
          while not Q2.EOF do
          begin
            IdxName:=Q2.FieldByName('name').AsString;
            Origin:=Q2.FieldByName('origin').AsString;
            // Skip auto-generated PK and autoindex entries
            if (Origin='pk') then
            begin
              Q2.Next;
              Continue;
            end;
            SetLength(Schema.Tables[I].Indexes, IdxCount+1);
            Schema.Tables[I].Indexes[IdxCount].IndexName:=IdxName;
            Schema.Tables[I].Indexes[IdxCount].IsUnique:=(Q2.FieldByName('unique').AsInteger<>0);
            Schema.Tables[I].Indexes[IdxCount].Columns:=nil;

            // Get index columns
            Q.SQL.Text:='PRAGMA index_info('+LegacyQuote(IdxName)+')';
            Q.Open;
            IdxColCount:=0;
            while not Q.EOF do
            begin
              SetLength(Schema.Tables[I].Indexes[IdxCount].Columns, IdxColCount+1);
              Schema.Tables[I].Indexes[IdxCount].Columns[IdxColCount]:=Q.FieldByName('name').AsString;
              Inc(IdxColCount);
              Q.Next;
            end;
            Q.Close;

            Inc(IdxCount);
            Q2.Next;
          end;
          Q2.Close;
        end;
      finally
        Q2.Free;
      end;
    finally
      Q.Free;
    end;
  except
    Schema.Free;
    raise;
  end;
  Result:=Schema;
end;


function LegacyIntrospectMySQL(aConnection: TSQLConnection): TOPSchemaInfo;
var
  Q, Q2: TSQLQuery;
  Schema: TOPSchemaInfo;
  TableCount, ColCount, FKCount, IdxCount: Integer;
  TableName, IdxName, PrevIdx: UTF8String;
  I: Integer;
begin
  Schema:=TOPSchemaInfo.Create;
  try
    Q:=TSQLQuery.Create(nil);
    try
      Q.Database:=aConnection;
      Q.Transaction:=aConnection.Transaction;

      // Get all user tables in current database
      Q.SQL.Text:='SELECT table_name FROM information_schema.tables '+
        'WHERE table_schema=DATABASE() AND table_type=''BASE TABLE'' '+
        'AND table_name NOT LIKE ''\\_opf\\_%'' ORDER BY table_name';
      Q.Open;
      TableCount:=0;
      while not Q.EOF do
      begin
        SetLength(Schema.Tables, TableCount+1);
        Schema.Tables[TableCount].TableName:=Q.Fields[0].AsString;
        Schema.Tables[TableCount].Columns:=nil;
        Schema.Tables[TableCount].PrimaryKey:=nil;
        Schema.Tables[TableCount].Indexes:=nil;
        Schema.Tables[TableCount].ForeignKeys:=nil;
        Inc(TableCount);
        Q.Next;
      end;
      Q.Close;

      Q2:=TSQLQuery.Create(nil);
      try
        Q2.Database:=aConnection;
        Q2.Transaction:=aConnection.Transaction;

        for I:=0 to TableCount-1 do
        begin
          TableName:=Schema.Tables[I].TableName;

          // Columns
          Q2.SQL.Text:='SELECT column_name, data_type, is_nullable, column_default, '+
            'character_maximum_length, numeric_precision, numeric_scale FROM information_schema.columns '+
            'WHERE table_schema=DATABASE() AND table_name='+QuotedStr(TableName)+' '+
            'ORDER BY ordinal_position';
          Q2.Open;
          ColCount:=0;
          while not Q2.EOF do
          begin
            SetLength(Schema.Tables[I].Columns, ColCount+1);
            Schema.Tables[I].Columns[ColCount].ColumnName:=Q2.FieldByName('column_name').AsString;
            Schema.Tables[I].Columns[ColCount].DataType:=Q2.FieldByName('data_type').AsString;
            Schema.Tables[I].Columns[ColCount].IsNullable:=(Q2.FieldByName('is_nullable').AsString='YES');
            Schema.Tables[I].Columns[ColCount].DefaultValue:=Q2.FieldByName('column_default').AsString;
            Schema.Tables[I].Columns[ColCount].MaxLength:=Q2.FieldByName('character_maximum_length').AsInteger;
            Schema.Tables[I].Columns[ColCount].NumericPrecision:=Q2.FieldByName('numeric_precision').AsInteger;
            Schema.Tables[I].Columns[ColCount].NumericScale:=Q2.FieldByName('numeric_scale').AsInteger;
            Inc(ColCount);
            Q2.Next;
          end;
          Q2.Close;

          // Primary key. Every MySQL primary key constraint is named PRIMARY:
          // the join must include the table, or all tables' keys are returned.
          Q2.SQL.Text:='SELECT kcu.column_name FROM information_schema.table_constraints tc '+
            'JOIN information_schema.key_column_usage kcu '+
            'ON tc.constraint_name=kcu.constraint_name AND tc.table_schema=kcu.table_schema '+
            'AND tc.table_name=kcu.table_name '+
            'WHERE tc.table_schema=DATABASE() AND tc.table_name='+QuotedStr(TableName)+' '+
            'AND tc.constraint_type=''PRIMARY KEY'' ORDER BY kcu.ordinal_position';
          Q2.Open;
          while not Q2.EOF do
          begin
            SetLength(Schema.Tables[I].PrimaryKey, Length(Schema.Tables[I].PrimaryKey)+1);
            Schema.Tables[I].PrimaryKey[High(Schema.Tables[I].PrimaryKey)]:=Q2.Fields[0].AsString;
            Q2.Next;
          end;
          Q2.Close;

          // Foreign keys
          Q2.SQL.Text:='SELECT tc.constraint_name, kcu.column_name, '+
            'kcu.referenced_table_name, kcu.referenced_column_name, rc.delete_rule '+
            'FROM information_schema.table_constraints tc '+
            'JOIN information_schema.key_column_usage kcu '+
            'ON tc.constraint_name=kcu.constraint_name AND tc.table_schema=kcu.table_schema '+
            'AND tc.table_name=kcu.table_name '+
            'JOIN information_schema.referential_constraints rc '+
            'ON tc.constraint_name=rc.constraint_name AND tc.table_schema=rc.constraint_schema '+
            'AND tc.table_name=rc.table_name '+
            'WHERE tc.table_schema=DATABASE() AND tc.table_name='+QuotedStr(TableName)+' '+
            'AND tc.constraint_type=''FOREIGN KEY''';
          Q2.Open;
          FKCount:=0;
          while not Q2.EOF do
          begin
            SetLength(Schema.Tables[I].ForeignKeys, FKCount+1);
            Schema.Tables[I].ForeignKeys[FKCount].ConstraintName:=Q2.FieldByName('constraint_name').AsString;
            Schema.Tables[I].ForeignKeys[FKCount].ColumnName:=Q2.FieldByName('column_name').AsString;
            Schema.Tables[I].ForeignKeys[FKCount].ReferencedTable:=Q2.FieldByName('referenced_table_name').AsString;
            Schema.Tables[I].ForeignKeys[FKCount].ReferencedColumn:=Q2.FieldByName('referenced_column_name').AsString;
            Schema.Tables[I].ForeignKeys[FKCount].OnDelete:=Q2.FieldByName('delete_rule').AsString;
            Inc(FKCount);
            Q2.Next;
          end;
          Q2.Close;

          // Indexes from information_schema.statistics. InnoDB creates an index
          // for each UNIQUE and FOREIGN KEY constraint, named after it: these
          // belong to the constraint, not to the model's indexes.
          Q2.SQL.Text:='SELECT index_name, non_unique, column_name '+
            'FROM information_schema.statistics '+
            'WHERE table_schema=DATABASE() AND table_name='+QuotedStr(TableName)+' '+
            'AND index_name<>''PRIMARY'' '+
            'AND index_name NOT IN (SELECT tc.constraint_name FROM information_schema.table_constraints tc '+
            '  WHERE tc.table_schema=DATABASE() AND tc.table_name='+QuotedStr(TableName)+' '+
            '  AND tc.constraint_type IN (''UNIQUE'',''FOREIGN KEY'')) '+
            'ORDER BY index_name, seq_in_index';
          Q2.Open;
          IdxCount:=0;
          PrevIdx:='';
          while not Q2.EOF do
          begin
            IdxName:=Q2.FieldByName('index_name').AsString;
            if IdxName<>PrevIdx then
            begin
              SetLength(Schema.Tables[I].Indexes, IdxCount+1);
              Schema.Tables[I].Indexes[IdxCount].IndexName:=IdxName;
              Schema.Tables[I].Indexes[IdxCount].IsUnique:=(Q2.FieldByName('non_unique').AsInteger=0);
              Schema.Tables[I].Indexes[IdxCount].Columns:=nil;
              PrevIdx:=IdxName;
              Inc(IdxCount);
            end;
            SetLength(Schema.Tables[I].Indexes[IdxCount-1].Columns,
              Length(Schema.Tables[I].Indexes[IdxCount-1].Columns)+1);
            Schema.Tables[I].Indexes[IdxCount-1].Columns[
              High(Schema.Tables[I].Indexes[IdxCount-1].Columns)]:=Q2.FieldByName('column_name').AsString;
            Q2.Next;
          end;
          Q2.Close;
        end;
      finally
        Q2.Free;
      end;
    finally
      Q.Free;
    end;
  except
    Schema.Free;
    raise;
  end;
  Result:=Schema;
end;


function LegacyIntrospectPostgreSQL(aConnection: TSQLConnection): TOPSchemaInfo;
var
  Q, Q2: TSQLQuery;
  Schema: TOPSchemaInfo;
  TableCount, ColCount, FKCount, IdxCount: Integer;
  TableName, IdxName, PrevIdx: UTF8String;
  I: Integer;
begin
  Schema:=TOPSchemaInfo.Create;
  try
    Q:=TSQLQuery.Create(nil);
    try
      Q.Database:=aConnection;
      Q.Transaction:=aConnection.Transaction;

      // Get all user tables in the current schema (the first one of the search_path)
      // _ is a LIKE wildcard: escape it
      Q.SQL.Text:='SELECT table_name FROM information_schema.tables '+
        'WHERE table_schema=current_schema() AND table_type=''BASE TABLE'' '+
        'AND lower(table_name) NOT LIKE ''\_opf\_%'' ESCAPE ''\'' ORDER BY table_name';
      Q.Open;
      TableCount:=0;
      while not Q.EOF do
      begin
        SetLength(Schema.Tables, TableCount+1);
        Schema.Tables[TableCount].TableName:=Q.Fields[0].AsString;
        Schema.Tables[TableCount].Columns:=nil;
        Schema.Tables[TableCount].PrimaryKey:=nil;
        Schema.Tables[TableCount].Indexes:=nil;
        Schema.Tables[TableCount].ForeignKeys:=nil;
        Inc(TableCount);
        Q.Next;
      end;
      Q.Close;

      Q2:=TSQLQuery.Create(nil);
      try
        Q2.Database:=aConnection;
        Q2.Transaction:=aConnection.Transaction;

        for I:=0 to TableCount-1 do
        begin
          TableName:=Schema.Tables[I].TableName;

          // Columns
          Q2.SQL.Text:='SELECT column_name, data_type, is_nullable, column_default, '+
            'character_maximum_length, numeric_precision, numeric_scale '+
            'FROM information_schema.columns '+
            'WHERE table_schema=current_schema() AND table_name='+QuotedStr(TableName)+' '+
            'ORDER BY ordinal_position';
          Q2.Open;
          ColCount:=0;
          while not Q2.EOF do
          begin
            SetLength(Schema.Tables[I].Columns, ColCount+1);
            Schema.Tables[I].Columns[ColCount].ColumnName:=Q2.FieldByName('column_name').AsString;
            Schema.Tables[I].Columns[ColCount].DataType:=Q2.FieldByName('data_type').AsString;
            Schema.Tables[I].Columns[ColCount].IsNullable:=(Q2.FieldByName('is_nullable').AsString='YES');
            Schema.Tables[I].Columns[ColCount].DefaultValue:=Q2.FieldByName('column_default').AsString;
            Schema.Tables[I].Columns[ColCount].MaxLength:=Q2.FieldByName('character_maximum_length').AsInteger;
            Schema.Tables[I].Columns[ColCount].NumericPrecision:=Q2.FieldByName('numeric_precision').AsInteger;
            Schema.Tables[I].Columns[ColCount].NumericScale:=Q2.FieldByName('numeric_scale').AsInteger;
            Inc(ColCount);
            Q2.Next;
          end;
          Q2.Close;

          // Primary key (join on the table too: constraint names are per table)
          Q2.SQL.Text:='SELECT kcu.column_name FROM information_schema.table_constraints tc '+
            'JOIN information_schema.key_column_usage kcu '+
            'ON tc.constraint_name=kcu.constraint_name AND tc.table_schema=kcu.table_schema '+
            'AND tc.table_name=kcu.table_name '+
            'WHERE tc.table_schema=current_schema() AND tc.table_name='+QuotedStr(TableName)+' '+
            'AND tc.constraint_type=''PRIMARY KEY'' ORDER BY kcu.ordinal_position';
          Q2.Open;
          while not Q2.EOF do
          begin
            SetLength(Schema.Tables[I].PrimaryKey, Length(Schema.Tables[I].PrimaryKey)+1);
            Schema.Tables[I].PrimaryKey[High(Schema.Tables[I].PrimaryKey)]:=Q2.Fields[0].AsString;
            Q2.Next;
          end;
          Q2.Close;

          // Foreign keys. Constraint names are only unique per table in PostgreSQL,
          // so information_schema joins by name can mix up tables: use pg_constraint.
          Q2.SQL.Text:='SELECT c.conname AS constraint_name, a.attname AS column_name, '+
            'rt.relname AS ref_table, ra.attname AS ref_column, '+
            'CASE c.confdeltype WHEN ''c'' THEN ''CASCADE'' WHEN ''n'' THEN ''SET NULL'' '+
            '  WHEN ''d'' THEN ''SET DEFAULT'' WHEN ''r'' THEN ''RESTRICT'' ELSE ''NO ACTION'' END AS delete_rule '+
            'FROM pg_catalog.pg_constraint c '+
            'JOIN pg_catalog.pg_class t ON t.oid=c.conrelid '+
            'JOIN pg_catalog.pg_namespace n ON n.oid=t.relnamespace '+
            'JOIN pg_catalog.pg_class rt ON rt.oid=c.confrelid '+
            'JOIN pg_catalog.pg_attribute a ON a.attrelid=c.conrelid AND a.attnum=c.conkey[1] '+
            'JOIN pg_catalog.pg_attribute ra ON ra.attrelid=c.confrelid AND ra.attnum=c.confkey[1] '+
            'WHERE c.contype=''f'' AND n.nspname=current_schema() AND t.relname='+QuotedStr(TableName);
          Q2.Open;
          FKCount:=0;
          while not Q2.EOF do
          begin
            SetLength(Schema.Tables[I].ForeignKeys, FKCount+1);
            Schema.Tables[I].ForeignKeys[FKCount].ConstraintName:=Q2.FieldByName('constraint_name').AsString;
            Schema.Tables[I].ForeignKeys[FKCount].ColumnName:=Q2.FieldByName('column_name').AsString;
            Schema.Tables[I].ForeignKeys[FKCount].ReferencedTable:=Q2.FieldByName('ref_table').AsString;
            Schema.Tables[I].ForeignKeys[FKCount].ReferencedColumn:=Q2.FieldByName('ref_column').AsString;
            Schema.Tables[I].ForeignKeys[FKCount].OnDelete:=Q2.FieldByName('delete_rule').AsString;
            Inc(FKCount);
            Q2.Next;
          end;
          Q2.Close;

          // Indexes (skip PK/unique-constraint indexes, use pg_catalog for reliable column names)
          Q2.SQL.Text:='SELECT ic.relname AS index_name, ix.indisunique AS is_unique, '+
            'a.attname AS col_name '+
            'FROM pg_catalog.pg_index ix '+
            'JOIN pg_catalog.pg_class tc ON ix.indrelid=tc.oid '+
            'JOIN pg_catalog.pg_class ic ON ix.indexrelid=ic.oid '+
            'JOIN pg_catalog.pg_namespace ns ON tc.relnamespace=ns.oid '+
            'JOIN pg_catalog.pg_attribute a ON a.attrelid=tc.oid AND a.attnum=ANY(ix.indkey) '+
            'WHERE ns.nspname=current_schema() AND tc.relname='+QuotedStr(TableName)+' '+
            'AND NOT ix.indisprimary '+
            'AND NOT EXISTS (SELECT 1 FROM pg_catalog.pg_constraint c '+
            '  WHERE c.conindid=ix.indexrelid AND c.contype IN (''p'',''u'')) '+
            'ORDER BY ic.relname, array_position(ix.indkey, a.attnum)';
          Q2.Open;
          IdxCount:=0;
          PrevIdx:='';
          while not Q2.EOF do
          begin
            IdxName:=Q2.FieldByName('index_name').AsString;
            if IdxName<>PrevIdx then
            begin
              SetLength(Schema.Tables[I].Indexes, IdxCount+1);
              Schema.Tables[I].Indexes[IdxCount].IndexName:=IdxName;
              Schema.Tables[I].Indexes[IdxCount].IsUnique:=Q2.FieldByName('is_unique').AsBoolean;
              Schema.Tables[I].Indexes[IdxCount].Columns:=nil;
              PrevIdx:=IdxName;
              Inc(IdxCount);
            end;
            SetLength(Schema.Tables[I].Indexes[IdxCount-1].Columns,
              Length(Schema.Tables[I].Indexes[IdxCount-1].Columns)+1);
            Schema.Tables[I].Indexes[IdxCount-1].Columns[
              High(Schema.Tables[I].Indexes[IdxCount-1].Columns)]:=Q2.FieldByName('col_name').AsString;
            Q2.Next;
          end;
          Q2.Close;
        end;
      finally
        Q2.Free;
      end;
    finally
      Q.Free;
    end;
  except
    Schema.Free;
    raise;
  end;
  Result:=Schema;
end;


function LegacyIntrospectFirebird(aConnection: TSQLConnection): TOPSchemaInfo;
var
  Q, Q2: TSQLQuery;
  Schema: TOPSchemaInfo;
  TableCount, ColCount, FKCount, IdxCount, IdxColCount: Integer;
  TableName, IdxName, PrevIdx, ConstraintType: UTF8String;
  I: Integer;
begin
  Schema:=TOPSchemaInfo.Create;
  try
    Q:=TSQLQuery.Create(nil);
    try
      Q.Database:=aConnection;
      Q.Transaction:=aConnection.Transaction;

      // Get all user tables
      // Internal tables: _OPF_ unquoted, or "_opf_..." when created quoted
      Q.SQL.Text:='SELECT TRIM(RDB$RELATION_NAME) FROM RDB$RELATIONS '+
        'WHERE COALESCE(RDB$SYSTEM_FLAG,0)=0 AND RDB$VIEW_BLR IS NULL '+
        'AND UPPER(TRIM(RDB$RELATION_NAME)) NOT STARTING WITH ''_OPF_'' '+
        'ORDER BY RDB$RELATION_NAME';
      Q.Open;
      TableCount:=0;
      while not Q.EOF do
      begin
        SetLength(Schema.Tables, TableCount+1);
        Schema.Tables[TableCount].TableName:=Trim(Q.Fields[0].AsString);
        Schema.Tables[TableCount].Columns:=nil;
        Schema.Tables[TableCount].PrimaryKey:=nil;
        Schema.Tables[TableCount].Indexes:=nil;
        Schema.Tables[TableCount].ForeignKeys:=nil;
        Inc(TableCount);
        Q.Next;
      end;
      Q.Close;

      Q2:=TSQLQuery.Create(nil);
      try
        Q2.Database:=aConnection;
        Q2.Transaction:=aConnection.Transaction;

        for I:=0 to TableCount-1 do
        begin
          TableName:=Schema.Tables[I].TableName;

          // Columns
          // Exact numerics are stored as integer types with a sub type or a scale.
          // NOT NULL can be set on the column or on its domain.
          Q2.SQL.Text:='SELECT TRIM(rf.RDB$FIELD_NAME) AS col_name, '+
            'TRIM(CASE '+
            'WHEN f.RDB$FIELD_TYPE IN (7,8,16,26) AND (COALESCE(f.RDB$FIELD_SUB_TYPE,0) IN (1,2) '+
            '  OR COALESCE(f.RDB$FIELD_SCALE,0)<0) THEN '+
            '  (CASE f.RDB$FIELD_SUB_TYPE WHEN 1 THEN ''NUMERIC'' ELSE ''DECIMAL'' END) '+
            'WHEN f.RDB$FIELD_TYPE=261 AND COALESCE(f.RDB$FIELD_SUB_TYPE,0)=1 THEN ''BLOB SUB_TYPE 1'' '+
            'ELSE (CASE f.RDB$FIELD_TYPE '+
            'WHEN 7 THEN ''SMALLINT'' WHEN 8 THEN ''INTEGER'' WHEN 16 THEN ''BIGINT'' '+
            'WHEN 26 THEN ''INT128'' '+
            'WHEN 10 THEN ''FLOAT'' WHEN 27 THEN ''DOUBLE PRECISION'' '+
            'WHEN 24 THEN ''DECFLOAT'' WHEN 25 THEN ''DECFLOAT'' '+
            'WHEN 37 THEN ''VARCHAR'' WHEN 14 THEN ''CHAR'' '+
            'WHEN 12 THEN ''DATE'' WHEN 13 THEN ''TIME'' WHEN 35 THEN ''TIMESTAMP'' '+
            'WHEN 28 THEN ''TIME WITH TIME ZONE'' WHEN 29 THEN ''TIMESTAMP WITH TIME ZONE'' '+
            'WHEN 261 THEN ''BLOB'' WHEN 23 THEN ''BOOLEAN'' '+
            'ELSE CAST(f.RDB$FIELD_TYPE AS VARCHAR(20)) END) END) AS data_type, '+
            'CASE WHEN COALESCE(rf.RDB$NULL_FLAG,f.RDB$NULL_FLAG,0)=1 THEN 0 ELSE 1 END AS is_nullable, '+
            'COALESCE(rf.RDB$DEFAULT_SOURCE,'''') AS dflt_value, '+
            'COALESCE(f.RDB$CHARACTER_LENGTH,0) AS max_len, '+
            'COALESCE(f.RDB$FIELD_PRECISION,0) AS num_prec, '+
            '-COALESCE(f.RDB$FIELD_SCALE,0) AS num_scale '+
            'FROM RDB$RELATION_FIELDS rf '+
            'JOIN RDB$FIELDS f ON rf.RDB$FIELD_SOURCE=f.RDB$FIELD_NAME '+
            'WHERE rf.RDB$RELATION_NAME='+QuotedStr(TableName)+' '+
            'ORDER BY rf.RDB$FIELD_POSITION';
          Q2.Open;
          ColCount:=0;
          while not Q2.EOF do
          begin
            SetLength(Schema.Tables[I].Columns, ColCount+1);
            Schema.Tables[I].Columns[ColCount].ColumnName:=Trim(Q2.FieldByName('col_name').AsString);
            Schema.Tables[I].Columns[ColCount].DataType:=Trim(Q2.FieldByName('data_type').AsString);
            Schema.Tables[I].Columns[ColCount].IsNullable:=(Q2.FieldByName('is_nullable').AsInteger=1);
            Schema.Tables[I].Columns[ColCount].DefaultValue:=Trim(Q2.FieldByName('dflt_value').AsString);
            Schema.Tables[I].Columns[ColCount].MaxLength:=Q2.FieldByName('max_len').AsInteger;
            Schema.Tables[I].Columns[ColCount].NumericPrecision:=Q2.FieldByName('num_prec').AsInteger;
            Schema.Tables[I].Columns[ColCount].NumericScale:=Q2.FieldByName('num_scale').AsInteger;
            Inc(ColCount);
            Q2.Next;
          end;
          Q2.Close;

          // Primary key
          Q2.SQL.Text:='SELECT TRIM(sg.RDB$FIELD_NAME) FROM RDB$RELATION_CONSTRAINTS rc '+
            'JOIN RDB$INDEX_SEGMENTS sg ON rc.RDB$INDEX_NAME=sg.RDB$INDEX_NAME '+
            'WHERE rc.RDB$RELATION_NAME='+QuotedStr(TableName)+' '+
            'AND rc.RDB$CONSTRAINT_TYPE=''PRIMARY KEY'' '+
            'ORDER BY sg.RDB$FIELD_POSITION';
          Q2.Open;
          while not Q2.EOF do
          begin
            SetLength(Schema.Tables[I].PrimaryKey, Length(Schema.Tables[I].PrimaryKey)+1);
            Schema.Tables[I].PrimaryKey[High(Schema.Tables[I].PrimaryKey)]:=Trim(Q2.Fields[0].AsString);
            Q2.Next;
          end;
          Q2.Close;

          // Foreign keys
          Q2.SQL.Text:='SELECT TRIM(rc.RDB$CONSTRAINT_NAME) AS fk_name, '+
            'TRIM(sg.RDB$FIELD_NAME) AS fk_col, '+
            'TRIM(rc2.RDB$RELATION_NAME) AS ref_table, '+
            'TRIM(sg2.RDB$FIELD_NAME) AS ref_col, '+
            'TRIM(refc.RDB$DELETE_RULE) AS del_rule '+
            'FROM RDB$RELATION_CONSTRAINTS rc '+
            'JOIN RDB$INDEX_SEGMENTS sg ON rc.RDB$INDEX_NAME=sg.RDB$INDEX_NAME '+
            'JOIN RDB$REF_CONSTRAINTS refc ON rc.RDB$CONSTRAINT_NAME=refc.RDB$CONSTRAINT_NAME '+
            'JOIN RDB$RELATION_CONSTRAINTS rc2 ON refc.RDB$CONST_NAME_UQ=rc2.RDB$CONSTRAINT_NAME '+
            'JOIN RDB$INDEX_SEGMENTS sg2 ON rc2.RDB$INDEX_NAME=sg2.RDB$INDEX_NAME '+
            'AND sg.RDB$FIELD_POSITION=sg2.RDB$FIELD_POSITION '+
            'WHERE rc.RDB$RELATION_NAME='+QuotedStr(TableName)+' '+
            'AND rc.RDB$CONSTRAINT_TYPE=''FOREIGN KEY''';
          Q2.Open;
          FKCount:=0;
          while not Q2.EOF do
          begin
            SetLength(Schema.Tables[I].ForeignKeys, FKCount+1);
            Schema.Tables[I].ForeignKeys[FKCount].ConstraintName:=Trim(Q2.FieldByName('fk_name').AsString);
            Schema.Tables[I].ForeignKeys[FKCount].ColumnName:=Trim(Q2.FieldByName('fk_col').AsString);
            Schema.Tables[I].ForeignKeys[FKCount].ReferencedTable:=Trim(Q2.FieldByName('ref_table').AsString);
            Schema.Tables[I].ForeignKeys[FKCount].ReferencedColumn:=Trim(Q2.FieldByName('ref_col').AsString);
            Schema.Tables[I].ForeignKeys[FKCount].OnDelete:=Trim(Q2.FieldByName('del_rule').AsString);
            Inc(FKCount);
            Q2.Next;
          end;
          Q2.Close;

          // Indexes (skip system and PK/FK indexes)
          Q2.SQL.Text:='SELECT TRIM(idx.RDB$INDEX_NAME) AS idx_name, '+
            'idx.RDB$UNIQUE_FLAG AS is_unique, '+
            'TRIM(sg.RDB$FIELD_NAME) AS col_name '+
            'FROM RDB$INDICES idx '+
            'JOIN RDB$INDEX_SEGMENTS sg ON idx.RDB$INDEX_NAME=sg.RDB$INDEX_NAME '+
            'WHERE idx.RDB$RELATION_NAME='+QuotedStr(TableName)+' '+
            'AND COALESCE(idx.RDB$SYSTEM_FLAG,0)=0 '+
            'AND NOT EXISTS (SELECT 1 FROM RDB$RELATION_CONSTRAINTS rc '+
            '  WHERE rc.RDB$INDEX_NAME=idx.RDB$INDEX_NAME) '+
            'ORDER BY idx.RDB$INDEX_NAME, sg.RDB$FIELD_POSITION';
          Q2.Open;
          IdxCount:=0;
          PrevIdx:='';
          while not Q2.EOF do
          begin
            IdxName:=Trim(Q2.FieldByName('idx_name').AsString);
            if IdxName<>PrevIdx then
            begin
              SetLength(Schema.Tables[I].Indexes, IdxCount+1);
              Schema.Tables[I].Indexes[IdxCount].IndexName:=IdxName;
              Schema.Tables[I].Indexes[IdxCount].IsUnique:=(Q2.FieldByName('is_unique').AsInteger=1);
              Schema.Tables[I].Indexes[IdxCount].Columns:=nil;
              PrevIdx:=IdxName;
              Inc(IdxCount);
            end;
            SetLength(Schema.Tables[I].Indexes[IdxCount-1].Columns,
              Length(Schema.Tables[I].Indexes[IdxCount-1].Columns)+1);
            Schema.Tables[I].Indexes[IdxCount-1].Columns[
              High(Schema.Tables[I].Indexes[IdxCount-1].Columns)]:=Trim(Q2.FieldByName('col_name').AsString);
            Q2.Next;
          end;
          Q2.Close;
        end;
      finally
        Q2.Free;
      end;
    finally
      Q.Free;
    end;
  except
    Schema.Free;
    raise;
  end;
  Result:=Schema;
end;


function LegacyIntrospectOracle(aConnection: TSQLConnection): TOPSchemaInfo;
var
  Q, Q2: TSQLQuery;
  Schema: TOPSchemaInfo;
  TableCount, ColCount, FKCount, IdxCount: Integer;
  TableName, IdxName, PrevIdx, DataType: UTF8String;
  I: Integer;
begin
  Schema:=TOPSchemaInfo.Create;
  try
    Q:=TSQLQuery.Create(nil);
    try
      Q.Database:=aConnection;
      Q.Transaction:=aConnection.Transaction;

      // Internal tables: _OPF_ unquoted, or "_opf_..." when created quoted
      Q.SQL.Text:='SELECT TABLE_NAME FROM USER_TABLES '+
        'WHERE DROPPED=''NO'' AND UPPER(TABLE_NAME) NOT LIKE ''\_OPF\_%'' ESCAPE ''\'' '+
        'ORDER BY TABLE_NAME';
      Q.Open;
      TableCount:=0;
      while not Q.EOF do
      begin
        SetLength(Schema.Tables, TableCount+1);
        Schema.Tables[TableCount].TableName:=Q.Fields[0].AsString;
        Schema.Tables[TableCount].Columns:=nil;
        Schema.Tables[TableCount].PrimaryKey:=nil;
        Schema.Tables[TableCount].Indexes:=nil;
        Schema.Tables[TableCount].ForeignKeys:=nil;
        Inc(TableCount);
        Q.Next;
      end;
      Q.Close;

      Q2:=TSQLQuery.Create(nil);
      try
        Q2.Database:=aConnection;
        Q2.Transaction:=aConnection.Transaction;

        for I:=0 to TableCount-1 do
        begin
          TableName:=Schema.Tables[I].TableName;

          // Columns
          Q2.SQL.Text:='SELECT COLUMN_NAME AS col_name, DATA_TYPE AS data_type, '+
            'NULLABLE AS is_nullable, DATA_DEFAULT AS dflt_value, '+
            'CASE WHEN DATA_TYPE IN (''CHAR'',''NCHAR'',''VARCHAR2'',''NVARCHAR2'') THEN CHAR_LENGTH ELSE 0 END AS max_len, '+
            'CASE WHEN DATA_TYPE=''NUMBER'' AND DATA_PRECISION IS NULL AND DATA_SCALE=0 THEN 38 '+
            '  WHEN DATA_TYPE=''NUMBER'' THEN NVL(DATA_PRECISION,0) ELSE 0 END AS num_prec, '+
            'CASE WHEN DATA_TYPE=''NUMBER'' THEN NVL(DATA_SCALE,0) ELSE 0 END AS num_scale '+
            'FROM USER_TAB_COLUMNS WHERE TABLE_NAME='+QuotedStr(TableName)+' '+
            'ORDER BY COLUMN_ID';
          Q2.Open;
          ColCount:=0;
          while not Q2.EOF do
          begin
            DataType:=Trim(Q2.FieldByName('data_type').AsString);
            SetLength(Schema.Tables[I].Columns, ColCount+1);
            Schema.Tables[I].Columns[ColCount].ColumnName:=Q2.FieldByName('col_name').AsString;
            Schema.Tables[I].Columns[ColCount].DataType:=DataType;
            Schema.Tables[I].Columns[ColCount].IsNullable:=(Q2.FieldByName('is_nullable').AsString='Y');
            Schema.Tables[I].Columns[ColCount].DefaultValue:=Trim(Q2.FieldByName('dflt_value').AsString);
            Schema.Tables[I].Columns[ColCount].MaxLength:=Q2.FieldByName('max_len').AsInteger;
            Schema.Tables[I].Columns[ColCount].NumericPrecision:=Q2.FieldByName('num_prec').AsInteger;
            Schema.Tables[I].Columns[ColCount].NumericScale:=Q2.FieldByName('num_scale').AsInteger;
            Inc(ColCount);
            Q2.Next;
          end;
          Q2.Close;

          // Primary key
          Q2.SQL.Text:='SELECT cc.COLUMN_NAME FROM USER_CONSTRAINTS c '+
            'JOIN USER_CONS_COLUMNS cc ON cc.CONSTRAINT_NAME=c.CONSTRAINT_NAME '+
            'WHERE c.TABLE_NAME='+QuotedStr(TableName)+' AND c.CONSTRAINT_TYPE=''P'' '+
            'ORDER BY cc.POSITION';
          Q2.Open;
          while not Q2.EOF do
          begin
            SetLength(Schema.Tables[I].PrimaryKey, Length(Schema.Tables[I].PrimaryKey)+1);
            Schema.Tables[I].PrimaryKey[High(Schema.Tables[I].PrimaryKey)]:=Q2.Fields[0].AsString;
            Q2.Next;
          end;
          Q2.Close;

          // Foreign keys
          Q2.SQL.Text:='SELECT c.CONSTRAINT_NAME AS fk_name, cc.COLUMN_NAME AS fk_col, '+
            'rc.TABLE_NAME AS ref_table, rcc.COLUMN_NAME AS ref_col, c.DELETE_RULE AS del_rule '+
            'FROM USER_CONSTRAINTS c '+
            'JOIN USER_CONS_COLUMNS cc ON cc.CONSTRAINT_NAME=c.CONSTRAINT_NAME '+
            'JOIN USER_CONSTRAINTS rc ON rc.CONSTRAINT_NAME=c.R_CONSTRAINT_NAME AND rc.OWNER=c.R_OWNER '+
            'JOIN USER_CONS_COLUMNS rcc ON rcc.CONSTRAINT_NAME=rc.CONSTRAINT_NAME AND rcc.POSITION=cc.POSITION '+
            'WHERE c.TABLE_NAME='+QuotedStr(TableName)+' AND c.CONSTRAINT_TYPE=''R'' '+
            'ORDER BY c.CONSTRAINT_NAME, cc.POSITION';
          Q2.Open;
          FKCount:=0;
          while not Q2.EOF do
          begin
            SetLength(Schema.Tables[I].ForeignKeys, FKCount+1);
            Schema.Tables[I].ForeignKeys[FKCount].ConstraintName:=Q2.FieldByName('fk_name').AsString;
            Schema.Tables[I].ForeignKeys[FKCount].ColumnName:=Q2.FieldByName('fk_col').AsString;
            Schema.Tables[I].ForeignKeys[FKCount].ReferencedTable:=Q2.FieldByName('ref_table').AsString;
            Schema.Tables[I].ForeignKeys[FKCount].ReferencedColumn:=Q2.FieldByName('ref_col').AsString;
            Schema.Tables[I].ForeignKeys[FKCount].OnDelete:=Trim(Q2.FieldByName('del_rule').AsString);
            Inc(FKCount);
            Q2.Next;
          end;
          Q2.Close;

          // Indexes, without those of primary key and unique constraints
          Q2.SQL.Text:='SELECT i.INDEX_NAME AS idx_name, i.UNIQUENESS AS uniqueness, ic.COLUMN_NAME AS col_name '+
            'FROM USER_INDEXES i '+
            'JOIN USER_IND_COLUMNS ic ON ic.INDEX_NAME=i.INDEX_NAME '+
            'WHERE i.TABLE_NAME='+QuotedStr(TableName)+' '+
            'AND NOT EXISTS (SELECT 1 FROM USER_CONSTRAINTS c '+
            '  WHERE c.INDEX_NAME=i.INDEX_NAME AND c.CONSTRAINT_TYPE IN (''P'',''U'')) '+
            'ORDER BY i.INDEX_NAME, ic.COLUMN_POSITION';
          Q2.Open;
          IdxCount:=0;
          PrevIdx:='';
          while not Q2.EOF do
          begin
            IdxName:=Q2.FieldByName('idx_name').AsString;
            if IdxName<>PrevIdx then
            begin
              SetLength(Schema.Tables[I].Indexes, IdxCount+1);
              Schema.Tables[I].Indexes[IdxCount].IndexName:=IdxName;
              Schema.Tables[I].Indexes[IdxCount].IsUnique:=(Q2.FieldByName('uniqueness').AsString='UNIQUE');
              Schema.Tables[I].Indexes[IdxCount].Columns:=nil;
              PrevIdx:=IdxName;
              Inc(IdxCount);
            end;
            SetLength(Schema.Tables[I].Indexes[IdxCount-1].Columns,
              Length(Schema.Tables[I].Indexes[IdxCount-1].Columns)+1);
            Schema.Tables[I].Indexes[IdxCount-1].Columns[
              High(Schema.Tables[I].Indexes[IdxCount-1].Columns)]:=Q2.FieldByName('col_name').AsString;
            Q2.Next;
          end;
          Q2.Close;
        end;
      finally
        Q2.Free;
      end;
    finally
      Q.Free;
    end;
  except
    Schema.Free;
    raise;
  end;
  Result:=Schema;
end;


function LegacyIntrospectSchema(aConnection: TSQLConnection; aDialect: TSQLDialect): TOPSchemaInfo;

begin
  case aDialect of
    dSQLite    : Result:=LegacyIntrospectSQLite(aConnection);
    dMySQL     : Result:=LegacyIntrospectMySQL(aConnection);
    dPostGres  : Result:=LegacyIntrospectPostgreSQL(aConnection);
    dFirebird,
    dFirebird3 : Result:=LegacyIntrospectFirebird(aConnection);
    dOracle    : Result:=LegacyIntrospectOracle(aConnection);
  else
    Result:=nil;
  end;
end;


end.
