{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2007 by Michael Van Canneyt, member of the
    Free Pascal development team

    MySQL 26.x Data Dictionary Engine Implementation.
    Adapted for this MySQL version by Aleksandar Milanovic.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpddmysql267;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, Data.Sqldb, Data.Dict.Base, Data.Dict.MysqlBase;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, sqldb, fpdatadict, fpddmysqlbase;
{$ENDIF FPC_DOTTEDUNITS}

Type
  { TSQLDBMySql267DDEngine }

  TSQLDBMySql267DDEngine = Class(TSQLDBMySQLDDEngine)
  Protected
    Function CreateConnection(AConnectString  : String) : TSQLConnection; override;
  Public
    Class function Description : string; override;
    Class function DBType : String; override;
  end;

Procedure RegisterMySQL267DDEngine;
Procedure UnRegisterMySQL267DDEngine;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses Data.SqlDb.Mysql267;
{$ELSE FPC_DOTTEDUNITS}
uses mysql267conn;
{$ENDIF FPC_DOTTEDUNITS}

Procedure RegisterMySQL267DDEngine;

begin
  RegisterDictionaryEngine(TSQLDBMySQL267DDEngine);
end;

Procedure UnRegisterMySQL267DDEngine;

begin
  UnRegisterDictionaryEngine(TSQLDBMySQL267DDEngine);
end;

{ TSQLDBMySql267DDEngine }

function TSQLDBMySql267DDEngine.CreateConnection(AConnectString: String
  ): TSQLConnection;
begin
  Result:={$IFDEF FPC_DOTTEDUNITS}Data.SqlDb.Mysql267{$ELSE}mysql267conn{$ENDIF}.TMySQL267Connection.Create(Self);
end;

class function TSQLDBMySql267DDEngine.Description: string;
begin
  Result:='Mysql 26.x connection using SQLDB';
end;

class function TSQLDBMySql267DDEngine.DBType: String;
begin
  Result:='MySQL 26.x';
end;

end.
