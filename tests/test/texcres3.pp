{ %RESULT=203 }
{ %TARGET=linux,win64,darwin }
{ A reserve of 2 entries: a third exception held at once while allocations fail ends the program with 203. }
program texcres3;

{$mode objfpc}

uses
  SysUtils, uexcres;

var
  lA, lB, lC: TResObj;

begin
  InstallFailingManager(True);
  if ReserveExceptionEntries(2)<>2 then
    begin
      Writeln('ReserveExceptionEntries(2) does not return 2');
      Halt(1);
    end;
  lA:=TResObj.Create;
  lB:=TResObj.Create;
  lC:=TResObj.Create;
  FailMode:=fmNil;
  try
    raise lA;
  except
    on TResObj do
      try
        raise lB;
      except
        on TResObj do
          try
            raise lC;
          except
            on TResObj do
              begin
                FailMode:=fmNone;
                Writeln('a third exception was recorded without memory');
                Halt(2);
              end;
          end;
      end;
  end;
  FailMode:=fmNone;
  Writeln('the third raise returned');
  Halt(3);
end.
