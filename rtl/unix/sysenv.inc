{ Current environment array of the process for Unix system units. }

{$if defined(linux) or defined(freebsd)}
var
  libc_environ: PPAnsiChar; weakexternal name 'environ';
{$endif}

function CurrentEnvP: PPAnsiChar;

begin
{$ifdef freebsd}
  { the dynamic loader starts a library without parameters }
  if islibrary then
{$endif freebsd}
{$if defined(linux) or defined(freebsd)}
  if assigned(@libc_environ) then
    exit(libc_environ);
{$endif}
  CurrentEnvP:=envp;
end;
