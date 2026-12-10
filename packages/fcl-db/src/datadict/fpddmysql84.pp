{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2007 by Michael Van Canneyt, member of the
    Free Pascal development team

    MySQL 8.4 Data Dictionary Engine Implementation.
    Adapted for this MySQL version by Aleksandar Milanovic.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpddmysql84;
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
  { TSQLDBMySql84DDEngine }

  TSQLDBMySql84DDEngine = Class(TSQLDBMySQLDDEngine)
  Protected
    Function CreateConnection(AConnectString  : String) : TSQLConnection; override;
  Public
    Class function Description : string; override;
    Class function DBType : String; override;
  end;

Procedure RegisterMySQL84DDEngine;
Procedure UnRegisterMySQL84DDEngine;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses Data.SqlDb.Mysql84;
{$ELSE FPC_DOTTEDUNITS}
uses mysql84conn;
{$ENDIF FPC_DOTTEDUNITS}

Procedure RegisterMySQL84DDEngine;

begin
  RegisterDictionaryEngine(TSQLDBMySQL84DDEngine);
end;

Procedure UnRegisterMySQL84DDEngine;

begin
  UnRegisterDictionaryEngine(TSQLDBMySQL84DDEngine);
end;

{ TSQLDBMySql84DDEngine }

function TSQLDBMySql84DDEngine.CreateConnection(AConnectString: String
  ): TSQLConnection;
begin
  Result:={$IFDEF FPC_DOTTEDUNITS}Data.SqlDb.Mysql84{$ELSE}mysql84conn{$ENDIF}.TMySQL84Connection.Create(Self);
end;

class function TSQLDBMySql84DDEngine.Description: string;
begin
  Result:='Mysql 8.4 connection using SQLDB';
end;

class function TSQLDBMySql84DDEngine.DBType: String;
begin
  Result:='MySQL 8.4';
end;

end.
