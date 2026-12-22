{ %result=42 }
{ %OPT=-O2 }
{ inline variables of the main program that an anonymous function uses, one of its nested routines
  too: Exit releases them, and those of the blocks it leaves }
program tinlvar23;

{$mode delphi}
{$modeswitch inlinevars}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences}

uses
  uinlvar23;

begin
  Expected := '-block -last -first ';
  var A: IInterface := TLog.Create('first');
  var N := 1;
  var F: TFunc := function: string

    procedure Nested;
    begin
      Inc(N);
      if not Assigned(A) then
        Halt(2);
    end;

    begin
      Nested;
      Result := 'f';
    end;
  if (F() <> 'f') or (N <> 2) then
    Halt(3);
  F := nil;
  var B: IInterface := TLog.Create('last');
  begin
    var C: IInterface := TLog.Create('block');
    if N = 2 then
      Exit;
  end;
  Halt(4);
end.