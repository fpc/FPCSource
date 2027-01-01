{ Resourcestring that is checked again when this unit is finalized, issue #41003 }
unit resstrfinal;

{$mode objfpc}{$h+}

interface

resourcestring
  rsFinal = 'Checked in finalization';

implementation

finalization
  if rsFinal<>'Checked in finalization' then
    begin
    writeln('Resourcestring lost its value before finalization');
    ExitCode:=1;
    end;
end.
