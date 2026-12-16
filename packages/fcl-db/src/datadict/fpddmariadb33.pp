{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2007 by Michael Van Canneyt, member of the
    Free Pascal development team

    MariaDB Connector/C 3.3 Data Dictionary Engine Implementation.
    Adapted for this MariaDB Connector/C version by Aleksandar Milanovic.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpddmariadb33;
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
  { TSQLDBMariaDB33DDEngine }

  TSQLDBMariaDB33DDEngine = Class(TSQLDBMySQLDDEngine)
  Protected
    Function CreateConnection(AConnectString  : String) : TSQLConnection; override;
  Public
    Class function Description : string; override;
    Class function DBType : String; override;
  end;

Procedure RegisterMariaDB33DDEngine;
Procedure UnRegisterMariaDB33DDEngine;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses Data.SqlDb.Mariadb33;
{$ELSE FPC_DOTTEDUNITS}
uses mariadb33conn;
{$ENDIF FPC_DOTTEDUNITS}

Procedure RegisterMariaDB33DDEngine;

begin
  RegisterDictionaryEngine(TSQLDBMariaDB33DDEngine);
end;

Procedure UnRegisterMariaDB33DDEngine;

begin
  UnRegisterDictionaryEngine(TSQLDBMariaDB33DDEngine);
end;

{ TSQLDBMariaDB33DDEngine }

function TSQLDBMariaDB33DDEngine.CreateConnection(AConnectString: String
  ): TSQLConnection;
begin
  Result:={$IFDEF FPC_DOTTEDUNITS}Data.SqlDb.Mariadb33{$ELSE}mariadb33conn{$ENDIF}.TMariaDB33Connection.Create(Self);
end;

class function TSQLDBMariaDB33DDEngine.Description: string;
begin
  Result:='MariaDB Connector/C 3.3 connection using SQLDB';
end;

class function TSQLDBMariaDB33DDEngine.DBType: String;
begin
  Result:='MariaDB 3.3';
end;

end.
