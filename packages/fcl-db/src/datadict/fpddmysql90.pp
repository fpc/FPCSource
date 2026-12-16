{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2007 by Michael Van Canneyt, member of the
    Free Pascal development team

    MySQL 9.x Data Dictionary Engine Implementation.
    Adapted for this MySQL version by Aleksandar Milanovic.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpddmysql90;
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
  { TSQLDBMySql90DDEngine }

  TSQLDBMySql90DDEngine = Class(TSQLDBMySQLDDEngine)
  Protected
    Function CreateConnection(AConnectString  : String) : TSQLConnection; override;
  Public
    Class function Description : string; override;
    Class function DBType : String; override;
  end;

Procedure RegisterMySQL90DDEngine;
Procedure UnRegisterMySQL90DDEngine;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses Data.SqlDb.Mysql90;
{$ELSE FPC_DOTTEDUNITS}
uses mysql90conn;
{$ENDIF FPC_DOTTEDUNITS}

Procedure RegisterMySQL90DDEngine;

begin
  RegisterDictionaryEngine(TSQLDBMySQL90DDEngine);
end;

Procedure UnRegisterMySQL90DDEngine;

begin
  UnRegisterDictionaryEngine(TSQLDBMySQL90DDEngine);
end;

{ TSQLDBMySql90DDEngine }

function TSQLDBMySql90DDEngine.CreateConnection(AConnectString: String
  ): TSQLConnection;
begin
  Result:={$IFDEF FPC_DOTTEDUNITS}Data.SqlDb.Mysql90{$ELSE}mysql90conn{$ENDIF}.TMySQL90Connection.Create(Self);
end;

class function TSQLDBMySql90DDEngine.Description: string;
begin
  Result:='Mysql 9.x connection using SQLDB';
end;

class function TSQLDBMySql90DDEngine.DBType: String;
begin
  Result:='MySQL 9.x';
end;

end.
