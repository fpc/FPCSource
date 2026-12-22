{ for tinlvar3: finalized after uinlvar3, which uses it, so it sees what the inline
  variables of uinlvar3's finalization released }
unit uinlvar3b;

{$mode delphi}

interface

var
  FinLog: string;

implementation

finalization
  if FinLog <> 'block end ' then
    Halt(5);
end.
