{ %target=linux }
{ %skiptarget=$nosharedlib }
{ %needlibrary }
{ %delfiles=tlibinit1a }

{ A library starts when it is loaded and stops when it is unloaded: the
  initialization of its unit and its own block have run, then its unit's
  finalization }

uses
  dynlibs;

const
  LibName='./libtlibinit1a.so';

type
  TIntFunc=function: longint; cdecl;
  TTellStop=procedure(p: plongint); cdecl;

var
  h: tlibhandle;
  check, count: TIntFunc;
  tell: TTellStop;

procedure Load;
  begin
    h:=loadlibrary(LibName);
    if h=nilhandle then
      begin
        writeln('not loaded: ',getloaderrorstr);
        halt(1);
      end;
    pointer(check):=getprocaddress(h,'CheckStart');
    pointer(count):=getprocaddress(h,'CountCall');
    pointer(tell):=getprocaddress(h,'TellStop');
    if not assigned(check) or not assigned(count) or not assigned(tell) then
      begin
        writeln('an export is missing');
        halt(2);
      end;
  end;

var
  started, stopped: longint;
begin
  Load;
  started:=check();
  if started<>173 then
    begin
      writeln('not started: ',started,', want 173');
      halt(3);
    end;
  count();
  stopped:=0;
  tell(@stopped);
  if not unloadlibrary(h) then
    begin
      writeln('not unloaded: ',getloaderrorstr);
      halt(5);
    end;
  if stopped>1 then
    begin
      writeln('stopped ',stopped,' times');
      halt(6);
    end;
  if stopped=0 then
    begin
      { musl keeps an unloaded library in memory: only one that has really gone
        must have stopped }
      Load;
      if count()=1 then
        begin
          writeln('unloaded, but not stopped');
          halt(4);
        end;
      tell(nil);
      writeln('kept in memory');
    end;
  writeln('ok');
end.
