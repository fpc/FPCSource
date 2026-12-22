{ inline variables of a unit's initialization and finalization, captured by functions that
  uinlvar22 calls when this unit is finalized already. Both sections use the same names, and a
  named routine inside each function reads the variable }
unit uinlvar22a;

{$mode delphi}
{$modeswitch inlinevars}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences}

interface

uses
  uinlvar22;

implementation

initialization
  var S: string := 'init';
  var L: IInterface := TLog.Create('init');
  FromInit := function: string
    function Value: string;
    begin
      Result := S;
    end;
    begin
      if Assigned(L) then
        Result := Value;
    end;
  { the section and the function share the variable }
  S := S + '!';

finalization
  var S: string := 'final';
  var L: IInterface := TLog.Create('final');
  FromFinal := function: string
    function Value: string;
    begin
      Result := S;
    end;
    begin
      if Assigned(L) then
        Result := Value;
    end;
  S := S + '!';
end.
