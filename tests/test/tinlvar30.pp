{ a Break or Continue out of the block of an inline variable of an exception handler that does not
  happen: a finally part on its way raises, and the exception is handled inside the block }
program tinlvar30;

{$mode delphi}
{$modeswitch inlinevars}

type
  TStop = class
  end;

function Run(aContinue, aRaise: Boolean): string;
var
  N: Integer;
begin
  Result := '';
  N := 0;
  while N < 3 do
    begin
      Inc(N);
      try
        raise TObject.Create;
      except
        var S: string := 'a';
        S := S + 'b';
        try
          try
            if aContinue then
              Continue
            else
              Break;
          finally
            raise TStop.Create;
          end;
        except
          Result := Result + 'c';
        end;
        if aRaise then
          raise;
        Result := Result + S;
      end;
      Result := Result + '-';
    end;
  Result := Result + '.';
end;

begin
  if Run(False, False) <> 'cab-cab-cab-.' then
    Halt(1);
  if Run(True, False) <> 'cab-cab-cab-.' then
    Halt(2);
  try
    Run(False, True);
    Halt(3);
  except
    on TStop do
      Halt(4);
    on TObject do
      ;
  end;
  Writeln('ok');
end.