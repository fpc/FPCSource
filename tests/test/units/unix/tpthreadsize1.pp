{ %target=linux,android,freebsd,darwin }

{ The pthread types are as large as those of the C library: the init functions
  do not write behind them }

{$mode objfpc}

uses
  cthreads, UnixType;

const
  Guard = $5A;

function pthread_mutexattr_init(p: Pointer): cint; cdecl; external 'c';
function pthread_condattr_init(p: Pointer): cint; cdecl; external 'c';
function pthread_attr_init(p: Pointer): cint; cdecl; external 'c';
function pthread_mutex_init(p, attr: Pointer): cint; cdecl; external 'c';
function pthread_cond_init(p, attr: Pointer): cint; cdecl; external 'c';
function pthread_rwlock_init(p, attr: Pointer): cint; cdecl; external 'c';

var
  { larger than each of the types }
  Aligned: array[0..31] of QWord;
  Buffer: array[0..255] of Byte absolute Aligned;
  Errors: Integer;

procedure Prepare;
begin
  FillChar(Buffer, SizeOf(Buffer), Guard);
end;

procedure Check(const Name: ShortString; Res: cint; Size: SizeInt);
var
  I: SizeInt;
begin
  if Res <> 0 then
    begin
      WriteLn(Name, ': result ', Res);
      Inc(Errors);
    end;
  for I := High(Buffer) downto Size do
    if Buffer[I] <> Guard then
      begin
        WriteLn(Name, ' has ', Size, ' bytes, byte ', I, ' is written');
        Inc(Errors);
        break;
      end;
end;

begin
  Prepare;
  Check('pthread_mutexattr_t', pthread_mutexattr_init(@Buffer), SizeOf(pthread_mutexattr_t));
  Prepare;
  Check('pthread_condattr_t', pthread_condattr_init(@Buffer), SizeOf(pthread_condattr_t));
  Prepare;
  Check('pthread_attr_t', pthread_attr_init(@Buffer), SizeOf(pthread_attr_t));
  Prepare;
  Check('pthread_mutex_t', pthread_mutex_init(@Buffer, nil), SizeOf(pthread_mutex_t));
  Prepare;
  Check('pthread_cond_t', pthread_cond_init(@Buffer, nil), SizeOf(pthread_cond_t));
  Prepare;
  Check('pthread_rwlock_t', pthread_rwlock_init(@Buffer, nil), SizeOf(pthread_rwlock_t));
  if Errors <> 0 then
    Halt(1);
  WriteLn('ok');
end.
