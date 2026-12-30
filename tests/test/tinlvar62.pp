{ inline variables captured by the anonymous functions of several loop passes: all passes share
  one variable. While, repeat and "for var x in" loops, a loop of the main program, and a
  function that changes the variable for the functions of the other passes }
program tinlvar62;

{$mode delphi}
{$modeswitch inlinevars}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences}

type
  TFunc = reference to function: Integer;
  TProc = reference to procedure;
  TFuncs = array[1..3] of TFunc;

procedure Check(aCode: Integer; aOk: Boolean);
begin
  if not aOk then
    begin
      Writeln('check ', aCode, ' failed');
      Halt(aCode);
    end;
end;

procedure CheckAll(aCode: Integer; const aFuncs: TFuncs; aExpected: Integer);
var
  I, Value: Integer;
begin
  for I := Low(aFuncs) to High(aFuncs) do
    begin
      Value := aFuncs[I]();
      if Value <> aExpected then
        begin
          Writeln('check ', aCode, ' failed: function ', I, ' returned ', Value,
            ', expected ', aExpected);
          Halt(aCode);
        end;
    end;
end;

procedure WhileLoop;
var
  Funcs: TFuncs;
  N: Integer;
begin
  N := 0;
  while N < 3 do
    begin
      Inc(N);
      var J := N * 10;
      Funcs[N] := function: Integer
        begin
          Result := J;
        end;
      { the function of this pass sees the value of this pass }
      Check(1, Funcs[N]() = N * 10);
    end;
  CheckAll(2, Funcs, 30);
end;

procedure RepeatLoop;
var
  Funcs: TFuncs;
  N: Integer;
begin
  N := 0;
  repeat
    Inc(N);
    var J := N * 10;
    Funcs[N] := function: Integer
      begin
        Result := J;
      end;
    Check(3, Funcs[N]() = N * 10);
  until N = 3;
  CheckAll(4, Funcs, 30);
end;

{ a variable of the loop body }
procedure ForInBody;
var
  Funcs: TFuncs;
  N: Integer;
begin
  N := 0;
  for var X in [5, 6, 7] do
    begin
      Inc(N);
      var J := X * 10;
      Funcs[N] := function: Integer
        begin
          Result := J;
        end;
      Check(5, Funcs[N]() = X * 10);
    end;
  CheckAll(6, Funcs, 70);
end;

{ the loop variable itself. Its value after the loop is not defined, so only check that all
  functions return the same }
procedure ForInVar;
var
  Funcs: TFuncs;
  N: Integer;
begin
  N := 0;
  for var X in [5, 6, 7] do
    begin
      Inc(N);
      Funcs[N] := function: Integer
        begin
          Result := X;
        end;
      Check(7, Funcs[N]() = X);
    end;
  CheckAll(8, Funcs, Funcs[1]());
end;

{ a function of one pass changes the variable, those of the other passes see it }
procedure ChangeInOtherPass;
var
  Getters: TFuncs;
  Incs: array[1..3] of TProc;
begin
  for var I := 1 to 3 do
    begin
      var J := I * 10;
      Getters[I] := function: Integer
        begin
          Result := J;
        end;
      Incs[I] := procedure
        begin
          Inc(J);
        end;
    end;
  CheckAll(9, Getters, 30);
  Incs[1]();
  CheckAll(10, Getters, 31);
  Incs[3]();
  Incs[2]();
  CheckAll(11, Getters, 33);
end;

begin
  WhileLoop;
  RepeatLoop;
  ForInBody;
  ForInVar;
  ChangeInOtherPass;

  { the same in the main program }
  var Getters: TFuncs;
  var Incs: array[1..3] of TProc;
  for var I := 1 to 3 do
    begin
      var J := I * 10;
      Getters[I] := function: Integer
        begin
          Result := J;
        end;
      Incs[I] := procedure
        begin
          Inc(J);
        end;
      Check(12, Getters[I]() = I * 10);
    end;
  CheckAll(13, Getters, 30);
  Incs[1]();
  CheckAll(14, Getters, 31);
  Incs[3]();
  CheckAll(15, Getters, 32);
end.
