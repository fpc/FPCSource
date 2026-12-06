{ %target=darwin }
{ %cpu=aarch64 }
{ %needlibrary }
{ %result=42 }

{ A library's finalization runs once: when the program unloads the library,
  also after a halt in the library that an exception left before any unit was
  finalized; when the program ends with the library still loaded, where the
  C exit handler the library's initialization registered also runs once;
  when a run-time error in the library ends the process, which reports the
  error once and, as in a program, does not write the line the finalization
  left in Output's buffer; and when the finalization of such a run assigns an
  exit procedure, which, as in a program, is not run. The last three run this
  program again with an argument, each in a process of its own whose exit code
  and output are checked; only the lines after the child says it loaded the
  library count. The program ends with 42 once every check passed. }
program tlibfini1b;

{$mode objfpc}{$h+}

uses
  dynlibs, sysutils, baseunix, unix;

const
  libname = 'libtlibfini1a.dylib';
  loadedline = 'tlibfini1b loaded';
  doneline = 'tlibfini1a finalized';
  handlerline = 'tlibfini1a handler';
  pendingline = 'tlibfini1a pending';
  lateline = 'tlibfini1a late';
  bufferedline = 'tlibfini1a buffered';
  queuedline = 'tlibfini1a queued';
  errorline = 'Runtime error ';
  error201line = 'Runtime error 201 at ';

type
  { what a child wrote after its "loaded" line: the number of each kind of
    line; errors counts every run-time error report, errors201 those of 201 }
  TChildLines = record
    done, errors, errors201, pending, handlers, late, buffered, queued: longint;
  end;

var
  h: TLibHandle;

procedure load;
begin
  h:=LoadLibrary(ExtractFilePath(ParamStr(0))+libname);
  if h=NilHandle then
    begin
      writeln('the library was not loaded');
      halt(1);
    end;
end;

function proc(const name: string): pointer;
begin
  result:=GetProcAddress(h,name);
  if not assigned(result) then
    begin
      writeln(name,' was not found');
      halt(2);
    end;
end;

procedure loaded;
begin
  writeln(loadedline);
  flush(output);
end;

function quoted(const s: string): string;
begin
  result:=''''+StringReplace(s,'''','''\''''',[rfReplaceAll])+'''';
end;

{ runs this program again with arg; returns its exit code and what it wrote }
function child(const arg: string; out lines: TChildLines): longint;
var
  capture, s: string;
  status: cint;
  f: textfile;
  seen: boolean;
begin
  capture:='tlibfini1b.'+IntToStr(GetProcessID)+'.'+arg;
  status:=fpsystem(quoted(ParamStr(0))+' '+arg+' > '+quoted(capture)+' 2>&1');
  if wifexited(status) then
    result:=wexitstatus(status)
  else
    result:=-1;
  lines:=Default(TChildLines);
  seen:=false;
  assignfile(f,capture);
  {$i-}
  reset(f);
  {$i+}
  if ioresult<>0 then
    begin
      writeln(arg,': no output was captured');
      halt(8);
    end;
  while not eof(f) do
    begin
      readln(f,s);
      if s=loadedline then
        seen:=true
      else if seen then
        begin
          if s=doneline then
            inc(lines.done)
          else if s=handlerline then
            inc(lines.handlers)
          else if s=pendingline then
            inc(lines.pending)
          else if s=lateline then
            inc(lines.late)
          else if s=bufferedline then
            inc(lines.buffered)
          else if s=queuedline then
            inc(lines.queued)
          else if copy(s,1,length(errorline))=errorline then
            begin
              inc(lines.errors);
              if copy(s,1,length(error201line))=error201line then
                inc(lines.errors201);
            end;
        end;
    end;
  closefile(f);
  deletefile(capture);
end;

var
  watch: procedure(p: plongint); cdecl;
  fail, faillate: procedure; cdecl;
  haltleft: function: longint; cdecl;
  finalized, code: longint;
  lines: TChildLines;
begin
  if ParamStr(1)='keep' then
    begin
      load;
      loaded;
      exit;
    end;
  if ParamStr(1)='fail' then
    begin
      load;
      pointer(fail):=proc('fail');
      loaded;
      fail();
      exit;
    end;
  if ParamStr(1)='late' then
    begin
      load;
      pointer(faillate):=proc('faillate');
      loaded;
      faillate();
      exit;
    end;
  load;
  pointer(watch):=proc('watch');
  finalized:=0;
  watch(@finalized);
  if not UnloadLibrary(h) then
    begin
      writeln('the library was not unloaded');
      halt(3);
    end;
  if finalized<>1 then
    begin
      writeln('unloaded: the library was finalized ',finalized,' times');
      halt(4);
    end;
  load;
  pointer(watch):=proc('watch');
  pointer(haltleft):=proc('haltleft');
  finalized:=0;
  watch(@finalized);
  if haltleft()<>1 then
    begin
      writeln('interrupted halt: the exit procedure''s exception was not caught');
      halt(11);
    end;
  if finalized<>0 then
    begin
      writeln('interrupted halt: the library was finalized ',finalized,' times before it was unloaded');
      halt(7);
    end;
  if not UnloadLibrary(h) then
    begin
      writeln('the library was not unloaded after the interrupted halt');
      halt(13);
    end;
  if finalized<>1 then
    begin
      writeln('unloaded after an interrupted halt: the library was finalized ',finalized,' times');
      halt(9);
    end;
  code:=child('keep',lines);
  if (code<>0) or (lines.done<>1) or (lines.errors<>0) then
    begin
      writeln('kept to the end: exit code ',code,', finalized ',lines.done,' times, ',lines.errors,' errors');
      halt(5);
    end;
  { counted, not ordered: the handler runs after the finalization where the
    library's __mod_term_func entry, or a registration of that entry that an
    LLVM code generator makes after the handler's, is called before it }
  if lines.handlers<>1 then
    begin
      writeln('kept to the end: the C exit handler ran ',lines.handlers,' times');
      halt(16);
    end;
  code:=child('fail',lines);
  if (code<>201) or (lines.done<>1) or (lines.errors<>1) or (lines.errors201<>1) then
    begin
      writeln('run-time error: exit code ',code,', finalized ',lines.done,' times, reported ',lines.errors,' times, ',lines.errors201,' of them as 201');
      halt(6);
    end;
  if (lines.queued<>1) or (lines.buffered<>0) then
    begin
      writeln('run-time error: the finalization''s line was in the buffer ',lines.queued,' times and written after it ',lines.buffered,' times');
      halt(15);
    end;
  code:=child('late',lines);
  if (code<>201) or (lines.done<>1) or (lines.errors<>1) or (lines.errors201<>1) or (lines.pending<>1) or (lines.late<>0) then
    begin
      writeln('run-time error, an exit procedure assigned by the finalization: exit code ',code,', finalized ',lines.done,' times, reported ',lines.errors,' times, ',lines.errors201,' of them as 201, the exit procedure pending ',lines.pending,' times, run ',lines.late,' times');
      halt(17);
    end;
  writeln('ok');
  halt(42);
end.
