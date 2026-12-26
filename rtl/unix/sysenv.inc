{ Current environment array of the process for Unix system units. }

{$ifdef linux}
var
  libc_environ: PPAnsiChar; weakexternal name 'environ';
{$endif linux}

function CurrentEnvP: PPAnsiChar;

begin
{$ifdef linux}
  if assigned(@libc_environ) then
    exit(libc_environ);
{$endif linux}
  CurrentEnvP:=envp;
end;
