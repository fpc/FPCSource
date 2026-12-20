{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2007 by Michael Van Canneyt, member of the
    Free Pascal development team

    Standard Data Dictionary Engines registration.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{
  This unit has a routine and a component to register standard distributed
  Data dictionary engines in an application. The Component version is meant for
  use in Lazarus: Drop it on a form, set the engines you want to see
  registered, and set active to true. When the form is created a run-time,
  the selected engines will be registered.

  The simple call takes an optional single argument, a set which tells
  the call which engines to register. If none is specified, all formats
  are registered.

}
{$IFNDEF FPC_DOTTEDUNITS}
unit FPDDRegStd;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, Data.Dict.Base;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, fpdatadict;
{$ENDIF FPC_DOTTEDUNITS}

Type
  TDataDictEngine = (teDBF,teFirebird,teOracle,teMySQL40,teMySQL41,teMySQL50,teMySQL55,teMySQL56,teMySQL57,
                       tePostgreSQL,teSQLite3,teODBC, teMSSQL,
                       teMySQL51,teMySQL80,teMySQL81,teMySQL83,teMySQL84,teMySQL90,teMySQL267,
                       teMariaDB31,teMariaDB33,teMariaDB34);
  TDataDictEngines = set of TDataDictEngine;

Const
  AllStdDDEngines = [teDBF,teFirebird,teOracle,teMySQL40,teMySQL41,teMySQL50,teMySQL55,teMySQL56,teMySQL57,
                     tePostgreSQL,teSQLite3,teODBC,teMSSQL,
                     teMySQL51,teMySQL80,teMySQL81,teMySQL83,teMySQL84,teMySQL90,teMySQL267,
                     teMariaDB31,teMariaDB33,teMariaDB34];

Type

  { TStandardDDEngines }

  TStandardDDEngines = Class(TComponent)
  Private
    FActive: Boolean;
    FRegistered,
    FEngines: TDataDictEngines;
    procedure SetActive(const AValue: Boolean);
    Procedure DoRegister;
    Procedure DoUnregister;
  Public
    Constructor Create(AOwner : TComponent); override;
    Procedure Loaded; override;
  Published
    Property Active : Boolean Read FActive Write SetActive;
    Property Engines : TDataDictEngines Read FEngines Write FEngines Default AllStdDDEngines;
  end;

Function RegisterStdDDEngines(Engines : TDataDictEngines) : TDataDictEngines; overload;
Function RegisterStdDDEngines : TDataDictEngines; overload;
Function UnRegisterStdDDEngines(Engines : TDataDictEngines) : TDataDictEngines;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  Data.Dict.Dbf,
  Data.Dict.Fb,
  Data.Dict.Pq,
  Data.Dict.Oracle,
  Data.Dict.Sqlite3,
  Data.Dict.Mysql40,
  Data.Dict.Mysql41,
  Data.Dict.Mysql50,
  Data.Dict.Mysql55,
  Data.Dict.Mysql56,
  Data.Dict.Mysql57,
  Data.Dict.Mssql,
  Data.Dict.Odbc,
  Data.Dict.Mysql51,
  Data.Dict.Mysql80,
  Data.Dict.Mysql81,
  Data.Dict.Mysql83,
  Data.Dict.Mysql84,
  Data.Dict.Mysql90,
  Data.Dict.Mysql267,
  Data.Dict.Mariadb31,
  Data.Dict.Mariadb33,
  Data.Dict.Mariadb34;
{$ELSE FPC_DOTTEDUNITS}
uses
  fpdddbf,
  fpddfb,
  fpddpq,
  fpddOracle,
  fpddsqlite3,
  fpddmysql40,
  fpddmysql41,
  fpddmysql50,
  fpddmysql55,
  fpddmysql56,
  fpddmysql57,
  fpddmssql,
  fpddodbc,
  fpddmysql51,
  fpddmysql80,
  fpddmysql81,
  fpddmysql83,
  fpddmysql84,
  fpddmysql90,
  fpddmysql267,
  fpddmariadb31,
  fpddmariadb33,
  fpddmariadb34;
{$ENDIF FPC_DOTTEDUNITS}

Const
  StdEngineClasses : Array [TDataDictEngine] of TFPDDEngineClass
                   = (TDBFDDEngine, TSQLDBFBDDEngine, TSQLDBOracleDDEngine,
                      TSQLDBMySql40DDEngine, TSQLDBMySql41DDEngine ,
                      TSQLDBMySql5DDEngine, TSQLDBMySql55DDEngine,
                      TSQLDBMySql56DDEngine, TSQLDBMySql57DDEngine,
                      TSQLDBPostGreSQLDDEngine,
                      TSQLDBSQLite3DDEngine,TSQLDBODBCDDEngine, TSQLDBMSSQLDDEngine,
                      TSQLDBMySql51DDEngine, TSQLDBMySql80DDEngine, TSQLDBMySql81DDEngine,
                      TSQLDBMySql83DDEngine, TSQLDBMySql84DDEngine, TSQLDBMySql90DDEngine,
                      TSQLDBMySql267DDEngine,
                      TSQLDBMariaDB31DDEngine, TSQLDBMariaDB33DDEngine, TSQLDBMariaDB34DDEngine);

  StdEngineRegs : Array [TDataDictEngine] of procedure
                = (@InitDBFImporter, @RegisterFBDDEngine, @RegisterOracleDDEngine,
                  @RegisterMySQL40DDEngine, @RegisterMySQL41DDEngine,
                  @RegisterMySQL50DDEngine, @RegisterMySQL55DDEngine,
                  @RegisterMySQL56DDEngine, @RegisterMySQL57DDEngine,
                  @RegisterPostgreSQLDDengine,
                  @RegisterSQLite3DDEngine, @RegisterODBCDDengine,@RegisterMSSQLDDEngine,
                  @RegisterMySQL51DDEngine, @RegisterMySQL80DDEngine, @RegisterMySQL81DDEngine,
                  @RegisterMySQL83DDEngine, @RegisterMySQL84DDEngine, @RegisterMySQL90DDEngine,
                  @RegisterMySQL267DDEngine,
                  @RegisterMariaDB31DDEngine, @RegisterMariaDB33DDEngine, @RegisterMariaDB34DDEngine);

  StdEngineUnRegs : Array [TDataDictEngine] of procedure
                = (@DoneDBFImporter, @UnRegisterFBDDEngine, @UnRegisterOracleDDEngine,
                  @UnRegisterMySQL40DDEngine, @UnRegisterMySQL41DDEngine,
                  @UnRegisterMySQL50DDEngine, @UnRegisterMySQL55DDEngine,
                  @UnRegisterMySQL56DDEngine, @UnRegisterMySQL57DDEngine,
                  @UnRegisterPostgreSQLDDengine,
                  @UnRegisterSQLite3DDEngine, @UnRegisterODBCDDengine,@UnRegisterMSSQLDDEngine,
                  @UnRegisterMySQL51DDEngine, @UnRegisterMySQL80DDEngine,
                  @UnRegisterMySQL81DDEngine, @UnRegisterMySQL83DDEngine,
                  @UnRegisterMySQL84DDEngine, @UnRegisterMySQL90DDEngine,
                  @UnRegisterMySQL267DDEngine,
                  @UnRegisterMariaDB31DDEngine, @UnRegisterMariaDB33DDEngine, @UnRegisterMariaDB34DDEngine);

function RegisterStdDDEngines(Engines: TDataDictEngines): TDataDictEngines;

Var
  E : TDataDictEngine;

begin
  Result:=[];
  For E:=Low(TDataDictEngine) to High(TDataDictEngine) do
    If (E in Engines) and (Not IsDictionaryEngineRegistered(StdEngineClasses[E])) then
      begin
      StdEngineRegs[E];
      Include(Result,E);
      end;
end;

function RegisterStdDDEngines: TDataDictEngines;
begin
  Result:=RegisterStdDDEngines(AllStdDDEngines);
end;

function UnRegisterStdDDEngines(Engines: TDataDictEngines): TDataDictEngines;

Var
  E : TDataDictEngine;

begin
  Result:=[];
  For E:=Low(TDataDictEngine) to High(TDataDictEngine) do
    If (E in Engines) and IsDictionaryEngineRegistered(StdEngineClasses[E]) then
      begin
      StdEngineUnRegs[E];
      Include(Result,E);
      end;

end;

{ TStandardDDEngines }

procedure TStandardDDEngines.SetActive(const AValue: Boolean);
begin
  if FActive=AValue then
    exit;
  FActive:=AValue;
  If Not (csLoading in ComponentState) then
    If Active then
      DoRegister
    else
      DoUnregister;
end;

procedure TStandardDDEngines.Loaded;
begin
  If FActive then
    DoRegister;
end;

procedure TStandardDDEngines.DoRegister;
begin
  FRegistered:=RegisterSTDDDengines(FEngines);
end;

procedure TStandardDDEngines.DoUnregister;
begin
  UnRegisterSTDDDengines(FRegistered);
end;

constructor TStandardDDEngines.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
end;

end.

