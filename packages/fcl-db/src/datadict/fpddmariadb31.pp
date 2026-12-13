{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2007 by Michael Van Canneyt, member of the
    Free Pascal development team

    MariaDB Connector/C 3.1 and 3.2 Data Dictionary Engine Implementation.
    Adapted for this MariaDB Connector/C version by Aleksandar Milanovic.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpddmariadb31;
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
  { TSQLDBMariaDB31DDEngine }

  TSQLDBMariaDB31DDEngine = Class(TSQLDBMySQLDDEngine)
  Protected
    Function CreateConnection(AConnectString  : String) : TSQLConnection; override;
  Public
    Class function Description : string; override;
    Class function DBType : String; override;
  end;

Procedure RegisterMariaDB31DDEngine;
Procedure UnRegisterMariaDB31DDEngine;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses Data.SqlDb.Mariadb31;
{$ELSE FPC_DOTTEDUNITS}
uses mariadb31conn;
{$ENDIF FPC_DOTTEDUNITS}

Procedure RegisterMariaDB31DDEngine;

begin
  RegisterDictionaryEngine(TSQLDBMariaDB31DDEngine);
end;

Procedure UnRegisterMariaDB31DDEngine;

begin
  UnRegisterDictionaryEngine(TSQLDBMariaDB31DDEngine);
end;

{ TSQLDBMariaDB31DDEngine }

function TSQLDBMariaDB31DDEngine.CreateConnection(AConnectString: String
  ): TSQLConnection;
begin
  Result:={$IFDEF FPC_DOTTEDUNITS}Data.SqlDb.Mariadb31{$ELSE}mariadb31conn{$ENDIF}.TMariaDB31Connection.Create(Self);
end;

class function TSQLDBMariaDB31DDEngine.Description: string;
begin
  Result:='MariaDB Connector/C 3.1 and 3.2 connection using SQLDB';
end;

class function TSQLDBMariaDB31DDEngine.DBType: String;
begin
  Result:='MariaDB 3.1';
end;

end.
