{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2005 by Michael Van Canneyt, Peter Vreman,
    & Daniel Mantione, members of the Free Pascal development team.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

unit si_dll;

{$ifdef CPUSPARC64}
  { Force PIC code for sparc64 cpu }
  {$PIC ON}
{$endif CPUSPARC64}

interface

{$i si_intf.inc}

implementation

{$i sysnr.inc}
{$i si_impl.inc}

{$ifndef CPUMIPS64}   { no weak externals there }
{ the GNU C library passes the program's argc, argv and envp to the start routine
  of a library; musl passes nothing, so what the routine stored can be anything }
procedure gnu_get_libc_version; cdecl; weakexternal name 'gnu_get_libc_version';

var
  libc_environ : pointer; weakexternal name 'environ';

const
  NoArguments : array[0..1] of pansichar = ('',nil);

{ called when the start routine has stored its parameters: without the GNU C
  library a library has no program arguments, and takes the environment from the
  C library }
procedure CheckStartParameters;
begin
  if assigned(@gnu_get_libc_version) or not assigned(@libc_environ) then
    exit;
{$ifdef FPC_HAS_INDIRECT_ENTRY_INFORMATION}
  SysInitEntryInformation.OS.argc:=1;
  SysInitEntryInformation.OS.argv:=@NoArguments;
  SysInitEntryInformation.OS.envp:=libc_environ;
{$else FPC_HAS_INDIRECT_ENTRY_INFORMATION}
  operatingsystem_parameter_argc:=1;
  operatingsystem_parameter_argv:=@NoArguments;
  operatingsystem_parameter_envp:=libc_environ;
{$endif FPC_HAS_INDIRECT_ENTRY_INFORMATION}
end;
{$endif CPUMIPS64}

{$i si_dll.inc}

end.
