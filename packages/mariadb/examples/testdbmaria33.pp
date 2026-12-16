program testdbmaria33;

{$mode objfpc}{$H+}

uses
  ctypes, mariadb33dyn;

Const
  CHost     : AnsiString = 'localhost';
  // the table which packages/mysql/scripts/mkdb creates
  CDataBase : AnsiString = 'testdb';
  CQuery1   : AnsiString = 'select * from FPdev';
  CQuery2   : AnsiString = 'select * from FPdev where ID between ? and ?';
  // short on purpose, so that longer values are fetched a second time
  CBufferLength = 9;

var
  Database : AnsiString;
  MySQL : PMYSQL;
  i : integer;
  fetchResult : cint;
  valueLength : culong;
  s : AnsiString;
  Res : PMYSQL_RES;
  Field: PMYSQL_FIELD;
  Row : MYSQL_ROW;

  Stmt : PMYSQL_STMT;
  BindParams : array[1..2] of MYSQL_BIND;
  param1: longint = 2;
  param2: longint = 5;
  BindRes : array of MYSQL_BIND;
  BindFields : array of record
    buffer: array[0..CBufferLength-1] of AnsiChar;
    length: culong;
    is_null: my_bool;
    error: my_bool;
  end;

procedure MySQLError(const Msg: AnsiString);
begin
  Writeln (stderr, Msg, ' (', mysql_errno(MySQL), ': ', mysql_error(MySQL), ')');
  halt(1);
end;

procedure MySQLStmtError(const Msg: AnsiString);
begin
  Writeln (stderr, Msg, ' (', mysql_stmt_errno(Stmt), ': ', mysql_stmt_error(Stmt), ')');
  halt(1);
end;

begin
  if ParamCount=1 then
    Database := ParamStr(1)
  else
    Database := CDatabase;

  // load client library
  InitialiseMySQL;

  Write ('Connecting to ', CHost, ' MariaDB...');
  MySQL := mysql_init(nil);
  if mysql_real_connect(MySQL, PAnsiChar(CHost), 'root', 'root', Nil, 0, Nil, CLIENT_MULTI_RESULTS) = nil then
    MySQLError('Couldn''t connect to MariaDB.');
  Writeln ('Done.');

  Writeln ('Connection data:');
  writeln ('Host info       : ',mysql_get_host_info(MySQL));
  writeln ('Server info     : ',mysql_stat(MySQL));
  writeln ('Client info     : ',mysql_get_client_info);

  Writeln ('Selecting Database ',DataBase,'...');
  if mysql_select_db(MySQL, PAnsiChar(DataBase)) <> 0 then
    MySQLError('Couldn''t select database '+Database);

  (*** Example using traditional API: ***)
  writeln ('Executing query : ',CQuery1,' ...');
  if mysql_query(MySQL, PAnsiChar(CQuery1)) <> 0 then
    MySQLError('Query failed');

  Res := mysql_store_result(MySQL);
  if Res=Nil then
    MySQLError('Query returned nil result.');
  Writeln ('Number of records returned  : ',mysql_num_rows  (Res));
  Writeln ('Number of fields per record : ',mysql_num_fields(Res));

  Row := mysql_fetch_row(Res);
  while (Row <> nil) do
    begin
    Write  ('(');
    for i:=0 to mysql_num_fields(Res)-1 do
      begin
      if i > 0 then Write(', ');
      Field := mysql_fetch_field_direct(Res, i);
      Write  (Field^.name, ': ', Row[i]);
      end;
    Writeln(')');
    Row := mysql_fetch_row(Res);
    end;
  Writeln ('Freeing memory occupied by result set...');
  mysql_free_result (Res);

  (*** Example using prepared statement API: ***)
  writeln ('Preparing query : ',CQuery2,' ...');
  Stmt := mysql_stmt_init(MySQL);
  if mysql_stmt_prepare(Stmt, PAnsiChar(CQuery2), length(CQuery2)) <> 0 then
    MySQLStmtError('Query preparation failed');
  Writeln ('Query has ', mysql_stmt_param_count(Stmt), ' parameters');

  // binding input parameters
  BindParams[1].buffer_type := MYSQL_TYPE_LONG;
  BindParams[1].buffer := @param1;
  BindParams[1].buffer_length := 0; // for integer type no need to specify
  BindParams[1].length := nil;
  BindParams[1].is_null := nil;

  BindParams[2].buffer_type := MYSQL_TYPE_LONG;
  BindParams[2].buffer := @param2;

  if mysql_stmt_bind_param(Stmt, @BindParams[1]) <> 0 then
    MySQLStmtError('Parameters binding failed');

  writeln ('Executing query : ',CQuery2,' ...');
  if mysql_stmt_execute(Stmt) <> 0 then
    MySQLStmtError('Query execution failed');

  Writeln ('Number of fields per record : ',mysql_stmt_field_count(Stmt));

  // prepare structures for output field binding
  SetLength(BindRes   , mysql_stmt_field_count(Stmt));
  SetLength(BindFields, mysql_stmt_field_count(Stmt));

  Res := mysql_stmt_result_metadata(Stmt); // Fetch result set meta information
  if Res=Nil then
    MySQLStmtError('Query returned no meta information');
  Field := mysql_fetch_fields(Res);

  // the client library converts every column to the requested string type
  for i:=0 to mysql_stmt_field_count(Stmt)-1 do
    begin
    BindRes[i].buffer_type := MYSQL_TYPE_STRING;
    BindRes[i].buffer_length := CBufferLength;
    BindRes[i].buffer := @BindFields[i].buffer;
    BindRes[i].length := @BindFields[i].length;
    BindRes[i].is_null := @BindFields[i].is_null;
    BindRes[i].error := @BindFields[i].error;
    end;

  if mysql_stmt_bind_result(Stmt, @BindRes[0]) <> 0 then
    MySQLStmtError('Bind result failed');

  // buffer the whole result, mysql_stmt_num_rows() needs it
  if mysql_stmt_store_result(Stmt) <> 0 then
    MySQLStmtError('Storing the result failed');
  Writeln ('Number of records returned  : ',mysql_stmt_num_rows(Stmt));

  // if output buffer is smaller than length of character data MYSQL_DATA_TRUNCATED is returned
  // and "error" member of MYSQL_BIND structure is set
  fetchResult := mysql_stmt_fetch(Stmt);
  while fetchResult in [0, MYSQL_DATA_TRUNCATED] do
    begin
    Write('(');
    for i:=0 to mysql_stmt_field_count(Stmt)-1 do
      begin
      if i > 0 then Write(', ');
      Write(Field[i].name, ': ');
      valueLength := BindFields[i].length;
      if BindFields[i].is_null <> 0 then
        Write('NULL')
      else if valueLength <= CBufferLength then
        begin
        SetString(s, PAnsiChar(@BindFields[i].buffer), valueLength);
        Write(s);
        end
      else
        begin
        // prepare buffer with required length
        SetLength(s, valueLength);
        BindRes[i].buffer := @s[1];
        BindRes[i].buffer_length := valueLength;
        // fetch again
        if mysql_stmt_fetch_column(Stmt, @BindRes[i], i, 0) <> 0 then
          MySQLStmtError('Fetching a long value failed');
        Write(s);
        // restore the binding, it is also what this program reads from
        BindRes[i].buffer := @BindFields[i].buffer;
        BindRes[i].buffer_length := CBufferLength;
        end;
      end;
    Writeln(')');
    fetchResult := mysql_stmt_fetch(Stmt);
    end;
  if fetchResult <> MYSQL_NO_DATA then
    MySQLStmtError('Fetching the result failed');

  mysql_free_result(Res); // Free the prepared result metadata
  mysql_stmt_free_result(Stmt);
  mysql_stmt_close(Stmt);

  Writeln ('Closing connection with MariaDB.');
  mysql_close(MySQL);
  // unload client library
  ReleaseMySQL;
  halt(0);
end.
