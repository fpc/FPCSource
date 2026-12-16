{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2007 by Michael Van Canneyt, member of the
    Free Pascal development team

    MySQL 8.3 Data Dictionary Engine Implementation.
    Adapted for this MySQL version by Aleksandar Milanovic.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpddmysql83;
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
  { TSQLDBMySql83DDEngine }

  TSQLDBMySql83DDEngine = Class(TSQLDBMySQLDDEngine)
  Protected
    Function CreateConnection(AConnectString  : String) : TSQLConnection; override;
  Public
    Class function Description : string; override;
    Class function DBType : String; override;
  end;

Procedure RegisterMySQL83DDEngine;
Procedure UnRegisterMySQL83DDEngine;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses Data.SqlDb.Mysql83;
{$ELSE FPC_DOTTEDUNITS}
uses mysql83conn;
{$ENDIF FPC_DOTTEDUNITS}

Procedure RegisterMySQL83DDEngine;

begin
  RegisterDictionaryEngine(TSQLDBMySQL83DDEngine);
end;

Procedure UnRegisterMySQL83DDEngine;

begin
  UnRegisterDictionaryEngine(TSQLDBMySQL83DDEngine);
end;

{ TSQLDBMySql83DDEngine }

function TSQLDBMySql83DDEngine.CreateConnection(AConnectString: String
  ): TSQLConnection;
begin
  Result:={$IFDEF FPC_DOTTEDUNITS}Data.SqlDb.Mysql83{$ELSE}mysql83conn{$ENDIF}.TMySQL83Connection.Create(Self);
end;

class function TSQLDBMySql83DDEngine.Description: string;
begin
  Result:='Mysql 8.3 connection using SQLDB';
end;

class function TSQLDBMySql83DDEngine.DBType: String;
begin
  Result:='MySQL 8.3';
end;

end.
