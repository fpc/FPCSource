{ %TARGET=linux,freebsd,darwin }
{ The destructor of a pthread key can use thread variables, when the thread was
  started by the RTL and when it was not. For a thread of the RTL it runs after
  the thread variables have been released }
program tthreadvarkey1;

{$mode objfpc}{$h+}

uses
  cthreads,SysUtils;

type
  TKey = {$ifdef darwin}PtrUInt{$else}LongInt{$endif};

function pthread_create(aThread: PPtrUInt; aAttr: Pointer; aStart: Pointer; aArg: Pointer): LongInt; cdecl; external 'c';
function pthread_join(aThread: PtrUInt; aResult: PPointer): LongInt; cdecl; external 'c';
function pthread_key_create(out aKey: TKey; aDestructor: Pointer): LongInt; cdecl; external 'c';
function pthread_setspecific(aKey: TKey; aValue: Pointer): LongInt; cdecl; external 'c';

threadvar
  gValue: LongInt;
  gText: string[20];

var
  gKey: TKey;
  gRuns: LongInt;
  gErrors: LongInt;


procedure KeyDestructor(aValue: Pointer); cdecl;

begin
  inc(gRuns);
  gValue:=PtrInt(aValue);
  gText:='key '+IntToStr(gValue);
  try
    raise Exception.Create(gText);
  except
    on E: Exception do
      if E.Message<>'key '+IntToStr(PtrInt(aValue)) then
        inc(gErrors);
  end;
  if gValue<>PtrInt(aValue) then
    inc(gErrors);
end;


procedure Work(aValue: PtrInt);

begin
  if gValue<>0 then
    inc(gErrors);
  gValue:=aValue;
  gText:='thread '+IntToStr(aValue);
  if pthread_setspecific(gKey,Pointer(aValue))<>0 then
    halt(2);
  if (gValue<>aValue) or (gText<>'thread '+IntToStr(aValue)) then
    inc(gErrors);
end;


function RTLThread(aArg: Pointer): PtrInt;

begin
  Work(PtrInt(aArg));
  Result:=0;
end;


function ForeignThread(aArg: Pointer): Pointer; cdecl;

begin
  Work(PtrInt(aArg));
  Result:=nil;
end;


const
  cRounds = 20;

var
  lThread: PtrUInt;
  lRTLThread: TThreadID;
  lIdx: LongInt;

begin
  gValue:=-1;
  InitMultiThreading;
  if pthread_key_create(gKey,@KeyDestructor)<>0 then
    halt(1);
  for lIdx:=1 to cRounds do
    begin
      lRTLThread:=BeginThread(@RTLThread,Pointer(PtrInt(lIdx)));
      WaitForThreadTerminate(lRTLThread,0);
      CloseThread(lRTLThread);
      if pthread_create(@lThread,nil,@ForeignThread,Pointer(PtrInt(100+lIdx)))<>0 then
        halt(3);
      pthread_join(lThread,nil);
    end;
  if (gRuns<>2*cRounds) or (gErrors<>0) or (gValue<>-1) then
    begin
      writeln('destructor calls: ',gRuns,', errors: ',gErrors,', main thread: ',gValue);
      halt(4);
    end;
  writeln('ok');
end.
