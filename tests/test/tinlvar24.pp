{ %result=42 }
{ as tinlvar23, but an exception nobody handles leaves the main program }
program tinlvar24;

{$mode delphi}
{$modeswitch inlinevars}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences}

uses
  uinlvar23;

begin
  Expected := '-block -last -first ';
  var A: IInterface := TLog.Create('first');
  var F: TFunc := function: string
    begin
      if Assigned(A) then
        Result := 'f';
    end;
  if F() <> 'f' then
    Halt(3);
  F := nil;
  var B: IInterface := TLog.Create('last');
  begin
    var C: IInterface := TLog.Create('block');
    raise TObject.Create;
  end;
end.