{ inline variables in a unit's initialization: a managed one is finalized at the end of
  its block }
program tinlvar3;

uses
  uinlvar3;

begin
  if InitLog <> 'init destroyed 42 ' then
    begin
      Writeln('got "', InitLog, '"');
      Halt(1);
    end;
  Writeln('ok');
end.
