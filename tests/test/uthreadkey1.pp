{ unit for tthreadkey1, before cthreads in its uses clause: the key it makes is
  older than the ones of cthreads, so the C library runs its destructor first }
unit uthreadkey1;

{$mode objfpc}

interface

var
  { how often the destructor ran, and the thread variable it saw last }
  Runs, Seen: longint;

{ for the calling thread: sets the thread variable, and has the destructor run }
procedure SetKey;

{ runs Code in a thread that is not started by the run time library. Ends: Code
  ends the thread itself, by EndThread }
procedure RunForeign(Code: TProcedure; Ends: boolean);

implementation

{$ifdef unix}
{$ifndef android}
{$linklib pthread}
{$endif android}
{$linklib c}

type
  TKeyDone = procedure(Value: pointer); cdecl;
  TKey = {$if defined(darwin) or defined(solaris)}ptruint{$else}longword{$endif};

function pthread_key_create(var Key: TKey; Done: TKeyDone): longint; cdecl; external;
function pthread_setspecific(Key: TKey; Value: pointer): longint; cdecl; external;

type
  TStart = function(Param: pointer): pointer; cdecl;

function pthread_create(var Thread: ptruint; Attr: pointer; Start: TStart; Param: pointer): longint; cdecl; external;
function pthread_join(Thread: ptruint; Res: ppointer): longint; cdecl; external;
function usleep(Microseconds: longword): longint; cdecl; external;

var
  Key: TKey;

threadvar
  Local: longint;

procedure KeyDone(Value: pointer); cdecl;
begin
  Local:=Local+5;
  Seen:=Local;
  InterlockedIncrement(Runs);
end;

procedure SetKey;
begin
  Local:=3;
  pthread_setspecific(Key,pointer(1));
end;

function Start(Param: pointer): pointer; cdecl;
begin
  TProcedure(Param)();
  Start:=nil;
end;

procedure RunForeign(Code: TProcedure; Ends: boolean);
var
  id: ptruint;
begin
  id:=0;
  if pthread_create(id,nil,@Start,codepointer(Code))<>0 then
    halt(10);
  if Ends then
    { EndThread detaches the thread: it must not be joined any more }
    usleep(50000)
  else
    pthread_join(id,nil);
end;

initialization
  pthread_key_create(Key,@KeyDone);
{$else unix}

procedure SetKey;
begin
end;

procedure RunForeign(Code: TProcedure; Ends: boolean);
begin
end;
{$endif unix}

end.
