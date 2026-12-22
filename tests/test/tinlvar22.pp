{ %OPT=-O2 }
{ inline variables of the main program and of a unit's initialization and finalization that an
  anonymous function uses: function and section share them, and they live as long as the
  function, not only as long as the section. A global variable is not captured }
program tinlvar22;

{$mode delphi}
{$modeswitch inlinevars}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences}

uses
  uinlvar22, uinlvar22a;

var
  Global: Integer;

procedure Check(aCode: Integer; aOk: Boolean);
begin
  if not aOk then
    begin
      Writeln('check ', aCode, ' failed');
      Halt(aCode);
    end;
end;

begin
  Global := 1;
  begin
    var N := 1;
    var L: IInterface := TLog.Create('main');
    var F: TFunc := function: string
      begin
        Inc(N);
        Inc(Global);
        if Assigned(L) then
          Result := 'called';
      end;
    N := 5;
    Check(1, F() = 'called');
    Check(2, N = 6);
    Check(3, Global = 2);
    { one function in another: the inner one uses a variable of the section and one of the
      outer function }
    var G: TFunc := function: string
      begin
        var M := 10;
        var H: TFunc := function: string
          begin
            N := N + M;
            Result := 'inner';
          end;
        M := 20;
        Result := H();
      end;
    Check(4, G() = 'inner');
    Check(5, N = 26);
  end;
  { a loop: every pass resets the one variable that all its functions share, as in a
    routine }
  var Last: TFunc;
  for var I := 1 to 3 do
    begin
      var T: string;
      Check(6, T = '');
      T := 'pass' + Chr(48 + I);
      Last := function: string
        begin
          Result := T;
        end;
    end;
  Check(7, Last() = 'pass3');
  { its variables are released when it ends: uinlvar22 checks that }
  Check(8, Log = '');
end.
