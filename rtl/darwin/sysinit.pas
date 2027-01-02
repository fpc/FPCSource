{
    This file is part of the Free Pascal run time library.
    Copyright (c) 1999-2000 by the Free Pascal development team

    Implements indirect entry point for executables and libraries

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit sysinit;

interface

implementation

procedure PascalMain; external name '_PASCALMAIN';
procedure SysEntry(constref info: TEntryInformation); external name 'FPC_SysEntry';
{$ifdef CPUAARCH64}
type
  TLibExitCallback = procedure(arg: pointer); cdecl;

procedure LibExit; external name 'FPC_LIB_EXIT';
function cxa_atexit(func: TLibExitCallback; arg, dso: pointer): longint; cdecl; external 'c' name '__cxa_atexit';
{$endif}

function NSGetArgc: plongint; cdecl; external 'c' name '_NSGetArgc';
function NSGetArgv: PPPAnsiChar; cdecl; external 'c' name '_NSGetArgv';

var
{$ifdef CPUAARCH64}
  { the Mach-O header of the image this unit is linked into }
  DsoHandle : record end; external name '___dso_handle';
{$endif}
  InitFinalTable : record end; external name 'INITFINAL';
  ThreadvarTablesTable : record end; external name 'FPC_THREADVARTABLES';
  {$ifndef FPC_WIDESTRING_EQUAL_UNICODESTRING}
  WideInitTables : record end; external name 'FPC_WIDEINITTABLES';
  {$endif}
  {$ifdef FPC_HAS_RESSTRINITS}
  ResStrInitTables : record end; external name 'FPC_RESSTRINITTABLES';
  {$endif}
  ResLocation: record end; external name 'FPC_RESLOCATION';
  ResourceStringTables : record end; external name 'FPC_RESOURCESTRINGTABLES';
  StkLen: SizeUInt; external name '__stklen';

const
  SysInitEntryInformation : TEntryInformation = (
    InitFinalTable : @InitFinalTable;
    ThreadvarTablesTable : @ThreadvarTablesTable;
    ResourceStringTables : @ResourceStringTables;
{$ifdef FPC_HAS_RESSTRINITS}
    ResStrInitTables : @ResStrInitTables;
{$else}
    ResStrInitTables : nil;
{$endif}
{$ifndef FPC_WIDESTRING_EQUAL_UNICODESTRING}
    WideInitTables : @WideInitTables;
{$endif}
    ResLocation : @ResLocation;
    PascalMain : @PascalMain;
    valgrind_used : false;
    OS: (
        argc: 0;
        argv: nil;
        envp: nil;
        stklen: 0;
      );
    );


procedure FPC_SYSTEMMAIN(argcparam: Longint; argvparam: PPAnsiChar; envpparam: PPAnsiChar); cdecl; [public];
begin
  SysInitEntryInformation.OS.argc := argcparam;
  SysInitEntryInformation.OS.argv := argvparam;
  SysInitEntryInformation.OS.envp := envpparam;
  SysInitEntryInformation.OS.stklen := StkLen;
  SysEntry(SysInitEntryInformation);
end;

{$ifdef CPUAARCH64}
procedure LibExitCallback(arg: pointer); cdecl;
begin
  LibExit;
end;
{$endif}

procedure FPC_LIBMAIN; cdecl; [public];
begin
  SysInitEntryInformation.OS.argc := NSGetArgc()^;
  SysInitEntryInformation.OS.argv := NSGetArgv()^;
{$ifdef CPUAARCH64}
  { the dynamic linker of macOS 27.2.1 ran the __mod_term_func entry of no
    arm64 image tested, so the library's finalization is also registered with
    the C library, which, if the registration succeeds, calls it when the
    library is unloaded or the process ends; registered before the units'
    initialization, so that, where this registration finalizes the library,
    the C library calls the exit handlers they register before it (newest
    first). Where the entry runs as well, or an LLVM code generator registers
    it through the C library itself (normally the newer registration, which
    then finalizes first), after a completed pass the later call finds no unit
    left and does nothing (fpc_lib_exit) }
  cxa_atexit(@LibExitCallback,nil,@DsoHandle);
{$endif}
  SysEntry(SysInitEntryInformation);
end;

end.
