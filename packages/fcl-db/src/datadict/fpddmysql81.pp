{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2007 by Michael Van Canneyt, member of the
    Free Pascal development team

    MySQL 8.1 and 8.2 Data Dictionary Engine Implementation.
    Adapted for this MySQL version by Aleksandar Milanovic.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpddmysql81;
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
  { TSQLDBMySql81DDEngine }

  TSQLDBMySql81DDEngine = Class(TSQLDBMySQLDDEngine)
  Protected
    Function CreateConnection(AConnectString  : String) : TSQLConnection; override;
  Public
    Class function Description : string; override;
    Class function DBType : String; override;
  end;

Procedure RegisterMySQL81DDEngine;
Procedure UnRegisterMySQL81DDEngine;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses Data.SqlDb.Mysql81;
{$ELSE FPC_DOTTEDUNITS}
uses mysql81conn;
{$ENDIF FPC_DOTTEDUNITS}

Procedure RegisterMySQL81DDEngine;

begin
  RegisterDictionaryEngine(TSQLDBMySQL81DDEngine);
end;

Procedure UnRegisterMySQL81DDEngine;

begin
  UnRegisterDictionaryEngine(TSQLDBMySQL81DDEngine);
end;

{ TSQLDBMySql81DDEngine }

function TSQLDBMySql81DDEngine.CreateConnection(AConnectString: String
  ): TSQLConnection;
begin
  Result:={$IFDEF FPC_DOTTEDUNITS}Data.SqlDb.Mysql81{$ELSE}mysql81conn{$ENDIF}.TMySQL81Connection.Create(Self);
end;

class function TSQLDBMySql81DDEngine.Description: string;
begin
  Result:='Mysql 8.1 and 8.2 connection using SQLDB';
end;

class function TSQLDBMySql81DDEngine.DBType: String;
begin
  Result:='MySQL 8.1';
end;

end.
