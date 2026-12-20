{ %TARGET=linux,win32,win64,darwin }
{ A reserve of 4 entries shared by 8 threads raising at once; afterwards all 4 are free again. }
program texcres6;

{$mode objfpc}

uses
{$ifdef unix}
  cthreads,
{$endif}
  SysUtils, uexcres;

const
  cThreadCount = 8;
  cRounds = 2000;

var
  gErrors: Longint;


// Raises nested and reraised exceptions cRounds times; counts the rounds that go wrong in gErrors.
function Worker(aParam: Pointer): PtrInt;

var
  i: Integer;
  lCaught: Boolean;

begin
  Result:=0;
  for i:=1 to cRounds do
    begin
      lCaught:=False;
      try
        try
          raise TResObj.Create;
        except
          on TResObj do
            try
              raise TResObj.Create;
            except
              on TResObj do
                raise;
            end;
        end;
      except
        on TResObj do
          lCaught:=True;
      end;
      if not lCaught then
        InterlockedIncrement(gErrors);
    end;
end;


var
  lIds: array[1..cThreadCount] of TThreadID;
  lA, lB, lC, lD: TResObj;
  lDeepest: Boolean;
  i: Integer;

begin
  InstallFailingManager(True);
  if ReserveExceptionEntries(4)<>4 then
    begin
      Writeln('ReserveExceptionEntries(4) does not return 4');
      Halt(1);
    end;
  for i:=1 to cThreadCount do
    lIds[i]:=BeginThread(@Worker,nil);
  for i:=1 to cThreadCount do
    begin
      WaitForThreadTerminate(lIds[i],0);
      CloseThread(lIds[i]);
    end;
  if gErrors<>0 then
    begin
      Writeln(gErrors,' rounds in the threads were not caught');
      Halt(2);
    end;
  lA:=TResObj.Create;
  lB:=TResObj.Create;
  lC:=TResObj.Create;
  lD:=TResObj.Create;
  lDeepest:=False;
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
              try
                raise lD;
              except
                on E: TResObj do
                  lDeepest:=E=lD;
              end;
          end;
      end;
  end;
  FailMode:=fmNone;
  if not lDeepest then
    begin
      Writeln('four exceptions at once without memory are not all recorded after the threads');
      Halt(3);
    end;
  Writeln('ok');
end.
