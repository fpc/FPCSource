{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2007 by Michael Van Canneyt, member of the
    Free Pascal development team

    MariaDB Connector/C 3.4 Data Dictionary Engine Implementation.
    Adapted for this MariaDB Connector/C version by Aleksandar Milanovic.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpddmariadb34;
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
  { TSQLDBMariaDB34DDEngine }

  TSQLDBMariaDB34DDEngine = Class(TSQLDBMySQLDDEngine)
  Protected
    Function CreateConnection(AConnectString  : String) : TSQLConnection; override;
  Public
    Class function Description : string; override;
    Class function DBType : String; override;
  end;

Procedure RegisterMariaDB34DDEngine;
Procedure UnRegisterMariaDB34DDEngine;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses Data.SqlDb.Mariadb34;
{$ELSE FPC_DOTTEDUNITS}
uses mariadb34conn;
{$ENDIF FPC_DOTTEDUNITS}

Procedure RegisterMariaDB34DDEngine;

begin
  RegisterDictionaryEngine(TSQLDBMariaDB34DDEngine);
end;

Procedure UnRegisterMariaDB34DDEngine;

begin
  UnRegisterDictionaryEngine(TSQLDBMariaDB34DDEngine);
end;

{ TSQLDBMariaDB34DDEngine }

function TSQLDBMariaDB34DDEngine.CreateConnection(AConnectString: String
  ): TSQLConnection;
begin
  Result:={$IFDEF FPC_DOTTEDUNITS}Data.SqlDb.Mariadb34{$ELSE}mariadb34conn{$ENDIF}.TMariaDB34Connection.Create(Self);
end;

class function TSQLDBMariaDB34DDEngine.Description: string;
begin
  Result:='MariaDB Connector/C 3.4 connection using SQLDB';
end;

class function TSQLDBMariaDB34DDEngine.DBType: String;
begin
  Result:='MariaDB 3.4';
end;

end.
