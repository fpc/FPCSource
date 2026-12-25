{
   This file is part of the Free Pascal run time library.
   Copyright (c) 1999-2000 by Michael Van Canneyt,
   BSD parts (c) 2000 by Marco van de Voort
   members of the Free Pascal development team.

   New linux unit. Linux only calls only. Will be renamed to linux.pp
   when 1.0.x support is killed off.

   See the file COPYING.FPC, included in this distribution,
   for details about the copyright.

   This program is distributed in the hope that it will be useful,
   but WITHOUT ANY WARRANTY;without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

**********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit Linux;
{$ENDIF FPC_DOTTEDUNITS}

{$i osdefs.inc}

{$packrecords c}
{$ifdef FPC_USE_LIBC}
 {$linklib rt} // for clock* functions
{$endif}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  UnixApi.Base, UnixApi.Types;
{$ELSE FPC_DOTTEDUNITS}
uses
  BaseUnix, unixtype;
{$ENDIF FPC_DOTTEDUNITS}

const
  O_CLOEXEC = {$IFDEF FPC_DOTTEDUNITS}UnixApi.Base{$ELSE}BaseUnix{$ENDIF}.O_CLOEXEC;

type
  { used by newer Linux headers }
  __u16 = Word;
  __s16 = Smallint;
  __u32 = DWord;
  __s32 = Longint;
  __u64 = QWord;
  __s64 = Int64;

type
  TSysInfo = record
    uptime: clong;                     //* Seconds since boot */
    loads: array[0..2] of culong;      //* 1, 5, and 15 minute load averages */
    totalram: culong;                  //* Total usable main memory size */
    freeram: culong;                   //* Available memory size */
    sharedram: culong;                 //* Amount of shared memory */
    bufferram: culong;                 //* Memory used by buffers */
    totalswap: culong;                 //* Total swap space size */
    freeswap: culong;                  //* swap space still available */
    procs: cushort;                    //* Number of current processes */
    pad: cushort;                      //* explicit padding for m68k */
    totalhigh: culong;                 //* Total high memory size */
    freehigh: culong;                  //* Available high memory size */
    mem_unit: cuint;                   //* Memory unit size in bytes */
{$ifndef cpu64}
    { the upper bound of the array below is negative for 64 bit cpus }
    _f: array[0..19-2*sizeof(clong)-sizeof(cint)] of cChar;  //* Padding: libc5 uses this.. */
{$endif cpu64}
  end;
  PSysInfo = ^TSysInfo;

function Sysinfo(Info: PSysinfo): cInt; {$ifdef FPC_USE_LIBC} cdecl; external name 'sysinfo'; {$endif}

const
  { getrandom flags }
  GRND_NONBLOCK        = $0001; // do not block, return -1 with errno set to EAGAIN
  GRND_RANDOM          = $0002; // use /dev/random source instead of /dev/urandom

function getrandom(buf: pointer; buflen: size_t; flags: cuint): ssize_t; {$ifdef FPC_USE_LIBC} cdecl; external name 'getrandom'; {$endif}

const
  CSIGNAL              = $000000ff; // signal mask to be sent at exit
  CLONE_VM             = $00000100; // set if VM shared between processes
  CLONE_FS             = $00000200; // set if fs info shared between processes
  CLONE_FILES          = $00000400; // set if open files shared between processes
  CLONE_SIGHAND        = $00000800; // set if signal handlers shared
  CLONE_PID            = $00001000; // set if pid shared
  CLONE_PTRACE         = $00002000; // Set if tracing continues on the child.
  CLONE_VFORK          = $00004000; // Set if the parent wants the child to wake it up on mm_release.
  CLONE_PARENT         = $00008000; // Set if we want to have the same parent as the cloner.
  CLONE_THREAD         = $00010000; // Set to add to same thread group.
  CLONE_NEWNS          = $00020000; // Set to create new namespace.
  CLONE_SYSVSEM        = $00040000; // Set to shared SVID SEM_UNDO semantics.
  CLONE_SETTLS         = $00080000; // Set TLS info.
  CLONE_PARENT_SETTID  = $00100000; // Store TID in userlevel buffer before MM copy.
  CLONE_CHILD_CLEARTID = $00200000; // Register exit futex and memory location to clear.
  CLONE_DETACHED       = $00400000; // Create clone detached.
  CLONE_UNTRACED       = $00800000; // Set if the tracing process can't force CLONE_PTRACE on this clone.
  CLONE_CHILD_SETTID   = $01000000; // Store TID in userlevel buffer in the child.
  CLONE_STOPPED        = $02000000; // Start in stopped state.


  FUTEX_WAIT            = 0;
  FUTEX_WAKE            = 1;
  FUTEX_FD              = 2;
  FUTEX_REQUEUE         = 3;
  FUTEX_CMP_REQUEUE     = 4;
  FUTEX_WAKE_OP         = 5;
  FUTEX_LOCK_PI         = 6;
  FUTEX_UNLOCK_PI       = 7;
  FUTEX_TRYLOCK_PI      = 8;

  FUTEX_OP_SET          = 0;   // *(int *)UADDR2 = OPARG;
  FUTEX_OP_ADD          = 1;   // *(int *)UADDR2 += OPARG;
  FUTEX_OP_OR           = 2;   // *(int *)UADDR2 |= OPARG;
  FUTEX_OP_ANDN         = 3;   // *(int *)UADDR2 &= ~OPARG;
  FUTEX_OP_XOR          = 4;   // *(int *)UADDR2 ^= OPARG;

  FUTEX_OP_OPARG_SHIFT  = 8;   // Use (1 << OPARG) instead of OPARG.

  FUTEX_OP_CMP_EQ       = 0;   // if (oldval == CMPARG) wake
  FUTEX_OP_CMP_NE       = 1;   // if (oldval != CMPARG) wake
  FUTEX_OP_CMP_LT       = 2;   // if (oldval < CMPARG) wake
  FUTEX_OP_CMP_LE       = 3;   // if (oldval <= CMPARG) wake
  FUTEX_OP_CMP_GT       = 4;   // if (oldval > CMPARG) wake
  FUTEX_OP_CMP_GE       = 5;   // if (oldval >= CMPARG) wake

{ FUTEX_WAKE_OP will perform atomically
   int oldval = *(int *)UADDR2;
   *(int *)UADDR2 = oldval OP OPARG;
   if (oldval CMP CMPARG)
     wake UADDR2; }

{$ifndef FPC_USE_LIBC}
{$ifndef android}
function futex(uaddr:Pcint;op,val:cint;timeout:Ptimespec;addr2:Pcint;val3:cint):cint;{$ifdef SYSTEMINLINE}inline;{$endif}
function futex(var uaddr;op,val:cint;timeout:Ptimespec;var addr2;val3:cint):cint;{$ifdef SYSTEMINLINE}inline;{$endif}
function futex(var uaddr;op,val:cint;var timeout:Ttimespec;var addr2;val3:cint):cint;{$ifdef SYSTEMINLINE}inline;{$endif}
// general aliases:
function futex(uaddr:Pcint;op,val:cint;timeout:Ptimespec):cint;{$ifdef SYSTEMINLINE}inline;{$endif}
function futex(var uaddr;op,val:cint;timeout:Ptimespec):cint;{$ifdef SYSTEMINLINE}inline;{$endif}
function futex(var uaddr;op,val:cint;var timeout:Ttimespec):cint;{$ifdef SYSTEMINLINE}inline;{$endif}
{$endif android}
{$else}
// futex is currently not exposed by glibc
//function futex(uaddr:Pcint;op,val:cint;timeout:Ptimespec;addr2:Pcint;val3:cint):cint; cdecl; external name 'futex';
//function futex(var uaddr;op,val:cint;timeout:Ptimespec;var addr2;val3:cint):cint; cdecl; external name 'futex';
//function futex(var uaddr;op,val:cint;var timeout:Ttimespec;var addr2;val3:cint):cint; cdecl; external name 'futex';
{$endif}

{$ifndef FPC_USE_LIBC}
function futex_op(op, oparg, cmp, cmparg: cint): cint; {$ifdef SYSTEMINLINE}inline;{$endif}
{$endif}

const
  POLLMSG     = $0400;
  POLLREMOVE  = $1000;
  POLLRDHUP   = $2000;

  EPOLLIN  = $01; { The associated file is available for read(2) operations. }
  EPOLLPRI = $02; { There is urgent data available for read(2) operations. }
  EPOLLOUT = $04; { The associated file is available for write(2) operations. }
  EPOLLERR = $08; { Error condition happened on the associated file descriptor. }
  EPOLLHUP = $10; { Hang up happened on the associated file descriptor. }
  EPOLLONESHOT = $40000000; { Sets the One-Shot behaviour for the associated file descriptor. }
  EPOLLET  = $80000000; { Sets  the  Edge  Triggered  behaviour  for  the  associated file descriptor. }

  { Valid opcodes ( "op" parameter ) to issue to epoll_ctl }
  EPOLL_CTL_ADD = 1;
  EPOLL_CTL_DEL = 2;
  EPOLL_CTL_MOD = 3;

  {Some console iotcl's.}
  GIO_FONT        = $4B60;  {gets font in expanded form}
  PIO_FONT        = $4B61;  {use font in expanded form}
  GIO_FONTX       = $4B6B;  {get font using struct consolefontdesc}
  PIO_FONTX       = $4B6C;  {set font using struct consolefontdesc}
  PIO_FONTRESET   = $4B6D;  {reset to default font}
  GIO_CMAP        = $4B70;  {gets colour palette on VGA+}
  PIO_CMAP        = $4B71;  {sets colour palette on VGA+}
  KIOCSOUND       = $4B2F;  {start sound generation (0 for off)}
  KDMKTONE        = $4B30;  {generate tone}
  KDGETLED        = $4B31;  {return current led state}
  KDSETLED        = $4B32;  {set led state [lights, not flags]}
  KDGKBTYPE       = $4B33;  {get keyboard type}
  KDADDIO         = $4B34;  {add i/o port as valid}
  KDDELIO         = $4B35;  {del i/o port as valid}
  KDENABIO        = $4B36;  {enable i/o to video board}
  KDDISABIO       = $4B37;  {disable i/o to video board}
  KDSETMODE       = $4B3A;  {set text/graphics mode}
  KDGETMODE       = $4B3B;  {get current mode}
  KDMAPDISP       = $4B3C;  {map display into address space}
  KDUNMAPDISP     = $4B3D;  {unmap display from address space}
  GIO_SCRNMAP     = $4B40;  {get screen mapping from kernel}
  PIO_SCRNMAP     = $4B41;  {put screen mapping table in kernel}
  GIO_UNISCRNMAP  = $4B69;  {get full Unicode screen mapping}
  PIO_UNISCRNMAP  = $4B6A;  {set full Unicode screen mapping}
  GIO_UNIMAP      = $4B66;  {get unicode-to-font mapping from kernel}
  PIO_UNIMAP      = $4B67;  {put unicode-to-font mapping in kernel}
  PIO_UNIMAPCLR   = $4B68;  {clear table, possibly advise hash algorithm}
  KDGKBDIACR      = $4B4A;  {read kernel accent table}
  KDSKBDIACR      = $4B4B;  {write kernel accent table}
  KDGETKEYCODE    = $4B4C;  {read kernel keycode table entry}
  KDSETKEYCODE    = $4B4D;  {write kernel keycode table entry}
  KDSIGACCEPT     = $4B4E;  {accept kbd generated signals}
  KDFONTOP        = $4B72;  {font operations}

  {Keyboard types (for KDGKBTYPE)}
  KB_84           = 1;
  KB_101          = 2;    {Normal PC keyboard.}
  KB_OTHER        = 3;

  {Keyboard LED constants.}
  LED_SCR         = 1;    {scroll lock led}
  LED_NUM         = 2;    {num lock led}
  LED_CAP         = 4;    {caps lock led}

  {Tty modes. (for KDSETMODE)}
  KD_TEXT         = 0;
  KD_GRAPHICS     = 1;
  KD_TEXT0        = 2;    {obsolete}
  KD_TEXT1        = 3;    {obsolete}

{$if defined(cpumips) or defined(cpumipsel)}
  MAP_GROWSDOWN  = $1000;       { stack-like segment }
  MAP_DENYWRITE  = $2000;       { ETXTBSY }
  MAP_EXECUTABLE = $4000;      { mark it as an executable }
  MAP_LOCKED     = $8000;      { pages are locked }
  MAP_NORESERVE  = $4000;      { don't check for reservations; not defined for linux/mips? }
{$else cpumips}
  MAP_GROWSDOWN  = $100;       { stack-like segment }
  MAP_DENYWRITE  = $800;       { ETXTBSY }
  MAP_EXECUTABLE = $1000;      { mark it as an executable }
  MAP_LOCKED     = $2000;      { pages are locked }
  MAP_NORESERVE  = $4000;      { don't check for reservations }
{$endif cpumips}

type
  TCloneFunc = function(args:pointer):longint;cdecl;

{$if defined(FPC_USE_LIBC) or defined(cpui386) or defined(cpux86_64) or defined(cpuaarch64)}
  {$define clone_implemented}
{$endif}

{$ifdef clone_implemented}
// Starts func(args) in a new process or thread with stack top sp; returns its id, or -1 and sets errno.
function clone(func:TCloneFunc;sp:pointer;flags:longint;args:pointer):longint; {$ifdef FPC_USE_LIBC} cdecl; external name 'clone'; {$endif}
{$endif}

{$if not defined(FPC_USE_LIBC) and not defined(android)}
{$if defined(cpui386) or defined(cpux86_64)}
const
  MODIFY_LDT_CONTENTS_DATA       = 0;
  MODIFY_LDT_CONTENTS_STACK      = 1;
  MODIFY_LDT_CONTENTS_CODE       = 2;

{ Flags for user_desc.flags }
  UD_SEG_32BIT            = $01;
  UD_CONTENTS_DATA        = MODIFY_LDT_CONTENTS_DATA  shl 1;
  UD_CONTENTS_STACK       = MODIFY_LDT_CONTENTS_STACK shl 1;
  UD_CONTENTS_CODE        = MODIFY_LDT_CONTENTS_CODE  shl 1;
  UD_READ_EXEC_ONLY       = $08;
  UD_LIMIT_IN_PAGES       = $10;
  UD_SEG_NOT_PRESENT      = $20;
  UD_USEABLE              = $40;
  UD_LM                   = $80;

type
  user_desc = record
    entry_number  : cuint;
    base_addr     : cuint;
    limit         : cuint;
    flags         : cuint;
  end;

  TUser_Desc = user_desc;
  PUser_Desc = ^user_desc;

function modify_ldt(func:cint;p:pointer;bytecount:culong):cint;
{$endif cpui386 or cpux86_64}
{$endif}

procedure sched_yield; {$ifdef FPC_USE_LIBC} cdecl; external name 'sched_yield'; {$endif}

type
  EPoll_Data = record
    case integer of
      0: (ptr: pointer);
      1: (fd: cint);
      2: (u32: cuint);
      3: (u64: cuint64);
  end;
  TEPoll_Data =  Epoll_Data;
  PEPoll_Data = ^Epoll_Data;

  { x86_64 uses a packed record so it is compatible with i386 }
  EPoll_Event = {$ifdef cpux86_64} packed {$endif} record
    Events: cuint32;
    Data  : TEpoll_Data;
  end;

  TEPoll_Event =  Epoll_Event;
  PEpoll_Event = ^Epoll_Event;


{ open an epoll file descriptor }
function epoll_create(size: cint): cint; {$ifdef FPC_USE_LIBC} cdecl; external name 'epoll_create'; {$endif}
function epoll_create1(flags: cint): cint; {$ifdef FPC_USE_LIBC} cdecl; external name 'epoll_create1'; {$endif}

{ control interface for an epoll descriptor }
function epoll_ctl(epfd, op, fd: cint; event: pepoll_event): cint; {$ifdef FPC_USE_LIBC} cdecl; external name 'epoll_ctl'; {$endif}

{ wait for an I/O event on an epoll file descriptor }
function epoll_wait(epfd: cint; events: pepoll_event; maxevents, timeout: cint): cint; {$ifdef FPC_USE_LIBC} cdecl; external name 'epoll_wait'; {$endif}
function epoll_pwait(epfd: cint; events: pepoll_event; maxevents, timeout: cint; sigmask: PSigSet): cint; {$ifdef FPC_USE_LIBC} cdecl; external name 'epoll_pwait'; {$endif}

type Puser_cap_header=^user_cap_header;
     user_cap_header=record
       version: cuint32;
       pid:cint;
     end;

     Puser_cap_data=^user_cap_data;
     user_cap_data=record
        effective,permitted,inheritable:cuint32;
     end;

{Get a capability.}
function capget(header:Puser_cap_header;data:Puser_cap_data):cint;{$ifdef FPC_USE_LIBC} cdecl; external name 'capget'; {$endif}
{Set a capability.}
function capset(header:Puser_cap_header;data:Puser_cap_data):cint;{$ifdef FPC_USE_LIBC} cdecl; external name 'capset'; {$endif}


const CAP_CHOWN            = 0;
      CAP_DAC_OVERRIDE     = 1;
      CAP_DAC_READ_SEARCH  = 2;
      CAP_FOWNER           = 3;
      CAP_FSETID           = 4;
      CAP_FS_MASK          = $1f;
      CAP_KILL             = 5;
      CAP_SETGID           = 6;
      CAP_SETUID           = 7;
      CAP_SETPCAP          = 8;
      CAP_LINUX_IMMUTABLE  = 9;
      CAP_NET_BIND_SERVICE = 10;
      CAP_NET_BROADCAST    = 11;
      CAP_NET_ADMIN        = 12;
      CAP_NET_RAW          = 13;
      CAP_IPC_LOCK         = 14;
      CAP_IPC_OWNER        = 15;
      CAP_SYS_MODULE       = 16;
      CAP_SYS_RAWIO        = 17;
      CAP_SYS_CHROOT       = 18;
      CAP_SYS_PTRACE       = 19;
      CAP_SYS_PACCT        = 20;
      CAP_SYS_ADMIN        = 21;
      CAP_SYS_BOOT         = 22;
      CAP_SYS_NICE         = 23;
      CAP_SYS_RESOURCE     = 24;
      CAP_SYS_TIME         = 25;
      CAP_SYS_TTY_CONFIG   = 26;
      CAP_MKNOD            = 27;
      CAP_LEASE            = 28;
      CAP_AUDIT_WRITE      = 29;
      CAP_AUDIT_CONTROL    = 30;

      LINUX_CAPABILITY_VERSION = $19980330;


//***********************************************SPLICE from kernel 2.6.17+****************************************
{$ifndef android}

const
{* Flags for SPLICE and VMSPLICE.  *}
  SPLICE_F_MOVE		= 1;   { Move pages instead of copying.  }
  SPLICE_F_NONBLOCK	= 2;   {* Don't block on the pipe splicing
                            (but we may still block on the fd
                                        we splice from/to).  *}
  SPLICE_F_MORE	    = 4;   {* Expect more data.  *}
  SPLICE_F_GIFT	    = 8;   {* Pages passed in are a gift.  *}

{$ifdef cpu86}
{* Splice address range into a pipe.  *}
function vmsplice (fdout: cInt; iov: PIOVec; count: size_t; flags: cuInt): cInt; {$ifdef FPC_USE_LIBC} cdecl; external name 'vmsplice'; {$ENDIF}

{* Splice two files together.  *}
function splice (fdin: cInt; offin: off64_t; fdout: cInt;
                             offout: off64_t; len: size_t; flags: cuInt): cInt; {$ifdef FPC_USE_LIBC} cdecl; external name 'splice'; {$ENDIF}

function tee(fd_in: cInt; fd_out: cInt; len: size_t; flags: cuInt): cInt; {$ifdef FPC_USE_LIBC} cdecl; external name 'tee'; {$ENDIF}

{$endif} // x86
{$endif android}

{$ifndef android}
const
  { flags for sync_file_range }
  SYNC_FILE_RANGE_WAIT_BEFORE = 1;
  SYNC_FILE_RANGE_WRITE       = 2;
  SYNC_FILE_RANGE_WAIT_AFTER  = 4;

function sync_file_range(fd: cInt; offset, nbytes: off64_t; flags: cuInt): cInt; {$ifdef FPC_USE_LIBC} cdecl; external name 'sync_file_range'; {$ENDIF}
{$endif android}
function fdatasync (fd: cint): cint; {$ifdef FPC_USE_LIBC} cdecl; external name 'sync_file_range'; {$ENDIF}

{$PACKRECORDS 1}

  { Flags for the parameter of inotify_init1.   }

Const
  IN_CLOEXEC  = &02000000;
  IN_NONBLOCK = &00004000;

Type
  inotify_event = record
    wd     : cint;
    mask   : cuint32;
    cookie : cuint32;
    len    : cuint32;
    name   : record end;
  end;
  Pinotify_event = ^inotify_event;

  { Supported events suitable for MASK parameter of INOTIFY_ADD_WATCH.   }

  const
    IN_ACCESS        = $00000001;     { File was accessed.   }
    IN_MODIFY        = $00000002;     { File was modified.   }
    IN_ATTRIB        = $00000004;     { Metadata changed.   }
    IN_CLOSE_WRITE   = $00000008;     { Writtable file was closed.   }
    IN_CLOSE_NOWRITE = $00000010;     { Unwrittable file closed.   }
    IN_OPEN          = $00000020;     { File was opened.   }
    IN_MOVED_FROM    = $00000040;     { File was moved from X.   }
    IN_MOVED_TO      = $00000080;     { File was moved to Y.   }

    IN_CLOSE         = IN_CLOSE_WRITE or IN_CLOSE_NOWRITE;      { Close.   }
    IN_MOVE          = IN_MOVED_FROM or IN_MOVED_TO;      { Moves.   }

    IN_CREATE        = $00000100;     { Subfile was created.   }
    IN_DELETE        = $00000200;     { Subfile was deleted.   }
    IN_DELETE_SELF   = $00000400;     { Self was deleted.   }
    IN_MOVE_SELF     = $00000800;     { Self was moved.   }

  { Events sent by the kernel.   }
    IN_UNMOUNT       = $00002000;     { Backing fs was unmounted.   }
    IN_Q_OVERFLOW    = $00004000;     { Event queued overflowed.   }
    IN_IGNORED       = $00008000;     { File was ignored.   }

  { Special flags.   }
    IN_ONLYDIR       = $01000000;     { Only watch the path if it is a directory.   }
    IN_DONT_FOLLOW   = $02000000;     { Do not follow a sym link.   }
    IN_MASK_ADD      = $20000000;     { Add to the mask of an already  existing watch.   }
    IN_ISDIR         = $40000000;     { Event occurred against dir.   }
    IN_ONESHOT       = $80000000;     { Only send event once.   }

  { All events which a program can wait on.   }
    IN_ALL_EVENTS = IN_ACCESS or IN_MODIFY or IN_ATTRIB or IN_CLOSE
                    or IN_OPEN or IN_MOVE or IN_CREATE or IN_DELETE
                    or IN_DELETE_SELF or IN_MOVE_SELF;


// these have _THROW in the header.
{ Create and initialize inotify instance.   }
function inotify_init: cint;  {$ifdef FPC_USE_LIBC} cdecl; external name 'inotify_init'; {$ENDIF}
{ Create and initialize inotify instance.   }
function inotify_init1(flags:cint):cint;  {$ifdef FPC_USE_LIBC} cdecl; external name 'inotify_init1'; {$ENDIF}

{ Add watch of object NAME to inotify instance FD.
  Notify about events specified by MASK.   }
function inotify_add_watch(fd:cint; name:PAnsiChar; mask:cuint32):cint;  {$ifdef FPC_USE_LIBC} cdecl; external name 'inotify_add_watch'; {$ENDIF}

{ Remove the watch specified by WD from the inotify instance FD.   }
function inotify_rm_watch(fd:cint; wd: cint):cint;  {$ifdef FPC_USE_LIBC} cdecl; external name 'inotify_rm_watch'; {$ENDIF}

{ clock_gettime, clock_settime, clock_getres }

Const
  // Taken from linux/time.h
  // Posix timers
  CLOCK_REALTIME                  = 0;
  CLOCK_MONOTONIC                 = 1;
  CLOCK_PROCESS_CPUTIME_ID        = 2;
  CLOCK_THREAD_CPUTIME_ID         = 3;
  CLOCK_MONOTONIC_RAW             = 4;
  CLOCK_REALTIME_COARSE           = 5;
  CLOCK_MONOTONIC_COARSE          = 6;
  // Linux specific
  CLOCK_SGI_CYCLE                 = 10;
  MAX_CLOCKS                      = 16;
  CLOCKS_MASK                     = CLOCK_REALTIME or CLOCK_MONOTONIC;
  CLOCKS_MONO                     = CLOCK_MONOTONIC;

Type
  clockid_t = cint;

// FPC_USE_LIBC unchecked, just to get it compiling again.
function clock_getres(clk_id : clockid_t; res : ptimespec) : cint; {$ifdef FPC_USE_LIBC} cdecl; external name 'clock_getres'; {$ENDIF}
function clock_gettime(clk_id : clockid_t; tp: ptimespec) : cint;  {$ifdef FPC_USE_LIBC} cdecl; external name 'clock_gettime'; {$ENDIF}
function clock_settime(clk_id : clockid_t; tp : ptimespec) : cint; {$ifdef FPC_USE_LIBC} cdecl; external name 'clock_settime'; {$ENDIF}

{ POSIX per-process timers: timer_create, timer_settime, timer_gettime, timer_getoverrun, timer_delete }

Const
  // sigevent.sigev_notify values
  SIGEV_SIGNAL    = 0;
  SIGEV_NONE      = 1;
  // Only with FPC_USE_LIBC: the C library calls sigev_notify_function in a new thread
  SIGEV_THREAD    = 2;
  SIGEV_THREAD_ID = 4;
  // timer_settime flag: it_value is an absolute time of the timer's clock
  TIMER_ABSTIME   = 1;
  SIGEV_MAX_SIZE  = 64;
  SIGEV_PAD_SIZE  = (SIGEV_MAX_SIZE-2*SizeOf(cint)-SizeOf(pointer)) div SizeOf(cint);

Type
{$ifdef FPC_USE_LIBC}
  timer_t = pointer;
{$else}
  timer_t = cint;
{$endif}
  ptimer_t = ^timer_t;

  sigval_t = record
    case integer of
      0: (sival_int : cint);
      1: (sival_ptr : pointer);
  end;
  TSigVal = sigval_t;

  TSigEvThreadProc = procedure(value : sigval_t); cdecl;

  sigevent = record
    sigev_value  : sigval_t;
    sigev_signo  : cint;
    sigev_notify : cint;
    case integer of
      0: (_pad : array[0..SIGEV_PAD_SIZE-1] of cint);
      1: (sigev_notify_thread_id : cint);
      2: (sigev_notify_function : TSigEvThreadProc;
          sigev_notify_attributes : pointer);
  end;
  TSigEvent = sigevent;
  psigevent = ^sigevent;

  itimerspec = record
    it_interval : timespec;
    it_value    : timespec;
  end;
  TITimerSpec = itimerspec;
  pitimerspec = ^itimerspec;

// Creates a timer on clock clk_id that notifies as sevp describes (nil: SIGALRM), and stores its id in timerid
function timer_create(clk_id : clockid_t; sevp : psigevent; timerid : ptimer_t) : cint; {$ifdef FPC_USE_LIBC} cdecl; external name 'timer_create'; {$ENDIF}
// Arms (it_value not zero) or disarms the timer; returns the previous setting in old_value when not nil
function timer_settime(timerid : timer_t; flags : cint; new_value : pitimerspec; old_value : pitimerspec) : cint; {$ifdef FPC_USE_LIBC} cdecl; external name 'timer_settime'; {$ENDIF}
// Returns the time until the next expiration and the interval of the timer
function timer_gettime(timerid : timer_t; curr_value : pitimerspec) : cint; {$ifdef FPC_USE_LIBC} cdecl; external name 'timer_gettime'; {$ENDIF}
// Returns the number of expirations between the generation and the delivery of the last timer signal
function timer_getoverrun(timerid : timer_t) : cint; {$ifdef FPC_USE_LIBC} cdecl; external name 'timer_getoverrun'; {$ENDIF}
// Deletes the timer
function timer_delete(timerid : timer_t) : cint; {$ifdef FPC_USE_LIBC} cdecl; external name 'timer_delete'; {$ENDIF}

function setregid(rgid,egid : uid_t): cint; {$ifdef FPC_USE_LIBC} cdecl; external name 'setregid'; {$ENDIF}
function setreuid(ruid,euid : uid_t): cint; {$ifdef FPC_USE_LIBC} cdecl; external name 'setreuid'; {$ENDIF}

Const
  STATX_TYPE = $00000001;
  STATX_MODE = $00000002;
  STATX_NLINK = $00000004;
  STATX_UID = $00000008;
  STATX_GID = $00000010;
  STATX_ATIME = $00000020;
  STATX_MTIME = $00000040;
  STATX_CTIME = $00000080;
  STATX_INO = $00000100;
  STATX_SIZE = $00000200;
  STATX_BLOCKS = $00000400;
  STATX_BASIC_STATS = $000007ff;
  STATX_BTIME = $00000800;
  STATX_ALL = $00000fff;
  STATX_MNT_ID = $00001000;
  STATX_DIOALIGN = $00002000;
  STATX_MNT_ID_UNIQUE = $00004000;
  STATX_SUBVOL = $00008000;
  STATX_WRITE_ATOMIC = $00010000;
  STATX_DIO_READ_ALIGN = $00020000;
  STATX__RESERVED = $80000000;
  STATX_ATTR_COMPRESSED = $00000004;
  STATX_ATTR_IMMUTABLE = $00000010;
  STATX_ATTR_APPEND = $00000020;
  STATX_ATTR_NODUMP = $00000040;
  STATX_ATTR_ENCRYPTED = $00000800;
  STATX_ATTR_AUTOMOUNT = $00001000;
  STATX_ATTR_MOUNT_ROOT = $00002000;
  STATX_ATTR_VERITY = $00100000;
  STATX_ATTR_DAX = $00200000;
  STATX_ATTR_WRITE_ATOMIC = $00400000;

Type
  statx_timestamp = record
    tv_sec : __s64;
    tv_nsec : __u32;
    __reserved : __s32;
  end;
  pstatx_timestamp = ^statx_timestamp;

  tstatx = record
    stx_mask : __u32;
    stx_blksize : __u32;
    stx_attributes : __u64;
    stx_nlink : __u32;
    stx_uid : __u32;
    stx_gid : __u32;
    stx_mode : __u16;
    __spare0 : array[0..0] of __u16;
    stx_ino : __u64;
    stx_size : __u64;
    stx_blocks : __u64;
    stx_attributes_mask : __u64;
    stx_atime : statx_timestamp;
    stx_btime : statx_timestamp;
    stx_ctime : statx_timestamp;
    stx_mtime : statx_timestamp;
    stx_rdev_major : __u32;
    stx_rdev_minor : __u32;
    stx_dev_major : __u32;
    stx_dev_minor : __u32;
    stx_mnt_id : __u64;                     { Linux 5.8, STATX_MNT_ID }
    stx_dio_mem_align : __u32;              { Linux 6.1, STATX_DIOALIGN }
    stx_dio_offset_align : __u32;
    stx_subvol : __u64;                     { Linux 6.10, STATX_SUBVOL }
    stx_atomic_write_unit_min : __u32;      { Linux 6.11, STATX_WRITE_ATOMIC }
    stx_atomic_write_unit_max : __u32;
    stx_atomic_write_segments_max : __u32;
    stx_dio_read_offset_align : __u32;      { Linux 6.14, STATX_DIO_READ_ALIGN }
    stx_atomic_write_unit_max_opt : __u32;  { Linux 6.16, STATX_WRITE_ATOMIC }
    __spare2 : array[0..0] of __u32;
    __spare3 : array[0..7] of __u64;
  end;
  pstatx = ^tstatx;

  function statx(dfd: cint; filename: PAnsiChar; flags,mask: cuint; var buf: tstatx):cint; {$ifdef FPC_USE_LIBC} cdecl; weakexternal name 'statx'; {$ENDIF}

Function utimensat(dfd: cint; path:PAnsiChar;const times:TTimespecArr;flags:cint):cint; {$ifdef FPC_USE_LIBC} cdecl; external name 'utimensat'; {$ENDIF}
Function futimens(fd: cint; const times:TTimespecArr):cint; {$ifdef FPC_USE_LIBC} cdecl; external name 'futimens'; {$ENDIF}

{$if defined(cpuriscv)}
  type
    priscv_hwprobe = ^triscv_hwprobe;
    triscv_hwprobe = record
      key : __s64;
      value : __u64;
    end;

  const
    RISCV_HWPROBE_KEY_MVENDORID = 0;
    RISCV_HWPROBE_KEY_MARCHID = 1;
    RISCV_HWPROBE_KEY_MIMPID = 2;
    RISCV_HWPROBE_KEY_BASE_BEHAVIOR = 3;
    RISCV_HWPROBE_BASE_BEHAVIOR_IMA = 1 shl 0;
    RISCV_HWPROBE_KEY_IMA_EXT_0 = 4;
    RISCV_HWPROBE_IMA_FD = 1 shl 0;
    RISCV_HWPROBE_IMA_C = 1 shl 1;
    RISCV_HWPROBE_IMA_V = 1 shl 2;
    RISCV_HWPROBE_EXT_ZBA = 1 shl 3;
    RISCV_HWPROBE_EXT_ZBB = 1 shl 4;
    RISCV_HWPROBE_EXT_ZBS = 1 shl 5;
    RISCV_HWPROBE_EXT_ZICBOZ = 1 shl 6;
    RISCV_HWPROBE_EXT_ZBC = 1 shl 7;
    RISCV_HWPROBE_EXT_ZBKB = 1 shl 8;
    RISCV_HWPROBE_EXT_ZBKC = 1 shl 9;
    RISCV_HWPROBE_EXT_ZBKX = 1 shl 10;
    RISCV_HWPROBE_EXT_ZKND = 1 shl 11;
    RISCV_HWPROBE_EXT_ZKNE = 1 shl 12;
    RISCV_HWPROBE_EXT_ZKNH = 1 shl 13;
    RISCV_HWPROBE_EXT_ZKSED = 1 shl 14;
    RISCV_HWPROBE_EXT_ZKSH = 1 shl 15;
    RISCV_HWPROBE_EXT_ZKT = 1 shl 16;
    RISCV_HWPROBE_EXT_ZVBB = 1 shl 17;
    RISCV_HWPROBE_EXT_ZVBC = 1 shl 18;
    RISCV_HWPROBE_EXT_ZVKB = 1 shl 19;
    RISCV_HWPROBE_EXT_ZVKG = 1 shl 20;
    RISCV_HWPROBE_EXT_ZVKNED = 1 shl 21;
    RISCV_HWPROBE_EXT_ZVKNHA = 1 shl 22;
    RISCV_HWPROBE_EXT_ZVKNHB = 1 shl 23;
    RISCV_HWPROBE_EXT_ZVKSED = 1 shl 24;
    RISCV_HWPROBE_EXT_ZVKSH = 1 shl 25;
    RISCV_HWPROBE_EXT_ZVKT = 1 shl 26;
    RISCV_HWPROBE_EXT_ZFH = 1 shl 27;
    RISCV_HWPROBE_EXT_ZFHMIN = 1 shl 28;
    RISCV_HWPROBE_EXT_ZIHINTNTL = 1 shl 29;
    RISCV_HWPROBE_EXT_ZVFH = 1 shl 30;
    RISCV_HWPROBE_EXT_ZVFHMIN = 1 shl 31;
    RISCV_HWPROBE_EXT_ZFA = 1 shl 32;
    RISCV_HWPROBE_EXT_ZTSO = 1 shl 33;
    RISCV_HWPROBE_EXT_ZACAS = 1 shl 34;
    RISCV_HWPROBE_EXT_ZICOND = 1 shl 35;
    RISCV_HWPROBE_EXT_ZIHINTPAUSE = 1 shl 36;
    RISCV_HWPROBE_EXT_ZVE32X = 1 shl 37;
    RISCV_HWPROBE_EXT_ZVE32F = 1 shl 38;
    RISCV_HWPROBE_EXT_ZVE64X = 1 shl 39;
    RISCV_HWPROBE_EXT_ZVE64F = 1 shl 40;
    RISCV_HWPROBE_EXT_ZVE64D = 1 shl 41;
    RISCV_HWPROBE_EXT_ZIMOP = 1 shl 42;
    RISCV_HWPROBE_EXT_ZCA = 1 shl 43;
    RISCV_HWPROBE_EXT_ZCB = 1 shl 44;
    RISCV_HWPROBE_EXT_ZCD = 1 shl 45;
    RISCV_HWPROBE_EXT_ZCF = 1 shl 46;
    RISCV_HWPROBE_EXT_ZCMOP = 1 shl 47;
    RISCV_HWPROBE_EXT_ZAWRS = 1 shl 48;
    RISCV_HWPROBE_EXT_SUPM = 1 shl 49;
    RISCV_HWPROBE_EXT_ZFBFMIN = 1 shl 50;
    RISCV_HWPROBE_EXT_ZIHPM = 1 shl 51;
    RISCV_HWPROBE_EXT_ZFBMIN = 1 shl 52;
    RISCV_HWPROBE_EXT_ZVFBFMIN =  1 shl 53;
    RISCV_HWPROBE_EXT_ZVFBFWMA =  1 shl 54;
    RISCV_HWPROBE_EXT_ZICBOM = 1 shl 55;
    RISCV_HWPROBE_EXT_ZAAMO = 1 shl 56;
    RISCV_HWPROBE_EXT_ZALRSC = 1 shl 57;
    RISCV_HWPROBE_EXT_ZABHA = 1 shl 58;

    RISCV_HWPROBE_KEY_CPUPERF_0 = 5;
    RISCV_HWPROBE_MISALIGNED_UNKNOWN = 0 shl 0;
    RISCV_HWPROBE_MISALIGNED_EMULATED = 1 shl 0;
    RISCV_HWPROBE_MISALIGNED_SLOW = 2 shl 0;
    RISCV_HWPROBE_MISALIGNED_FAST = 3 shl 0;
    RISCV_HWPROBE_MISALIGNED_UNSUPPORTED = 4 shl 0;
    RISCV_HWPROBE_MISALIGNED_MASK = 7 shl 0;
    RISCV_HWPROBE_KEY_ZICBOZ_BLOCK_SIZE = 6;
    RISCV_HWPROBE_KEY_HIGHEST_VIRT_ADDRESS = 7;
    RISCV_HWPROBE_KEY_TIME_CSR_FREQ = 8;
    RISCV_HWPROBE_KEY_MISALIGNED_SCALAR_PERF = 9;
    RISCV_HWPROBE_MISALIGNED_SCALAR_UNKNOWN = 0;
    RISCV_HWPROBE_MISALIGNED_SCALAR_EMULATED = 1;
    RISCV_HWPROBE_MISALIGNED_SCALAR_SLOW = 2;
    RISCV_HWPROBE_MISALIGNED_SCALAR_FAST = 3;
    RISCV_HWPROBE_MISALIGNED_SCALAR_UNSUPPORTED = 4;
    RISCV_HWPROBE_KEY_MISALIGNED_VECTOR_PERF = 10;
    RISCV_HWPROBE_MISALIGNED_VECTOR_UNKNOWN = 0;
    RISCV_HWPROBE_MISALIGNED_VECTOR_SLOW = 2;
    RISCV_HWPROBE_MISALIGNED_VECTOR_FAST = 3;
    RISCV_HWPROBE_MISALIGNED_VECTOR_UNSUPPORTED = 4;
    RISCV_HWPROBE_WHICH_CPUS = 1 shl 0;

function riscv_hwprobe(pairs:priscv_hwprobe; pair_count:size_t; cpusetsize:size_t; cpus:pdword; flags:dword):longint;
{$ifdef FPC_USE_LIBC}
 cdecl; external name '__riscv_hwprobe';
{$endif}
{$endif defined(cpuriscv)}

implementation


{$if not defined(FPC_USE_LIBC) or defined(cpui386) or defined(cpux86_64)}
{ needed for modify_ldt on x86 }
{$IFDEF FPC_DOTTEDUNITS}
Uses UnixApi.SysCall;
{$ELSE FPC_DOTTEDUNITS}
Uses Syscall;
{$ENDIF FPC_DOTTEDUNITS}
{$endif not defined(FPC_USE_LIBC) or defined(cpui386) or defined(cpux86_64)}

{$i time64.inc}

{$ifndef FPC_USE_LIBC}
function Sysinfo(Info: PSysinfo): cInt;
begin
  Sysinfo := do_SysCall(SysCall_nr_Sysinfo, TSysParam(info));
end;

function getrandom(buf: pointer; buflen: size_t; flags: cuint): ssize_t;
begin
  getrandom := do_SysCall(syscall_nr_getrandom, TSysParam(buf),
    TSysParam(buflen), TSysParam(flags));
end;

{$ifdef clone_implemented}
{$if defined(cpux86_64) or defined(cpuaarch64)}
// Clone syscall whose child runs aFunc(aArgs) on the 16-byte aligned aSp and exits with its result; returns the raw syscall result.
function do_clone(aFunc:TCloneFunc;aSp:pointer;aFlags:longint;aArgs:pointer):longint; assembler; nostackframe;
{$ifdef cpux86_64}
asm
        andq    $0xfffffffffffffff0,%rsi
        subq    $16,%rsi
        movq    %rcx,8(%rsi)
        movq    %rdi,0(%rsi)
        movl    %edx,%edi
        xorl    %edx,%edx
        xorl    %r10d,%r10d
        xorl    %r8d,%r8d
        movl    $syscall_nr_clone,%eax
        syscall
        testq   %rax,%rax
        jz      .Lchild
        ret
.Lchild:
        xorl    %ebp,%ebp
        popq    %rax
        popq    %rdi
        call    *%rax
        movl    %eax,%edi
        movl    $syscall_nr_exit,%eax
        syscall
end;
{$endif cpux86_64}
{$ifdef cpuaarch64}
asm
        mov     x10,x0
        mov     x11,x3
        and     x1,x1,#0xfffffffffffffff0
        mov     w0,w2
        mov     x2,xzr
        mov     x3,xzr
        mov     x4,xzr
        mov     x8,syscall_nr_clone
        svc     #0
        cbz     x0,.Lchild
        ret
.Lchild:
        mov     x29,xzr
        mov     x30,xzr
        mov     x0,x11
        blr     x10
        mov     x8,syscall_nr_exit
        svc     #0
end;
{$endif cpuaarch64}
{$endif cpux86_64 or cpuaarch64}


function clone(func:TCloneFunc;sp:pointer;flags:longint;args:pointer):longint;

begin
  if (pointer(func)=nil) or (sp=nil) then
    begin
    fpseterrno(ESysEINVAL);
    exit(-1);
    end;
{$if defined(cpux86_64) or defined(cpuaarch64)}
  clone:=do_clone(func,sp,flags,args);
{$endif}
{$ifdef cpui386}
{$ASMMODE ATT}
  asm
        { Insert the argument onto the new stack. }
        movl    sp,%ecx
        subl    $8,%ecx
        movl    args,%eax
        movl    %eax,4(%ecx)

        { Save the function pointer as the zeroth argument.
          It will be popped off in the child in the ebx frobbing below. }
        movl    func,%eax
        movl    %eax,0(%ecx)

        { Do the system call }
        pushl   %ebx
        movl    flags,%ebx
        movl    syscall_nr_clone,%eax
        int     $0x80
        popl    %ebx
        test    %eax,%eax
        jnz     .Lclone_end

        { We're in the new thread }
        subl    %ebp,%ebp       { terminate the stack frame }
        call    *%ebx
        { exit process }
        movl    %eax,%ebx
        movl    syscall_nr_exit,%eax
        int     $0x80

.Lclone_end:
        movl    %eax,__RESULT
  end;
{$endif cpui386}
  if clone<0 then
    begin
    fpseterrno(-clone);
    clone:=-1;
    end;
end;
{$endif}

procedure sched_yield;

begin
  do_syscall(syscall_nr_sched_yield);
end;

function epoll_create(size: cint): cint;
begin
{$if defined(generic_linux_syscalls)}
  epoll_create := do_syscall(syscall_nr_epoll_create1,0);
{$else}
  epoll_create := do_syscall(syscall_nr_epoll_create,tsysparam(size));
{$endif}
end;

function epoll_ctl(epfd, op, fd: cint; event: pepoll_event): cint;
begin
  epoll_ctl := do_syscall(syscall_nr_epoll_ctl, tsysparam(epfd),
    tsysparam(op), tsysparam(fd), tsysparam(event));
end;

function epoll_wait(epfd: cint; events: pepoll_event; maxevents, timeout: cint): cint;
begin
{$if defined(generic_linux_syscalls)}
  epoll_wait := do_syscall(syscall_nr_epoll_pwait, tsysparam(epfd),
    tsysparam(events), tsysparam(maxevents), tsysparam(timeout),0,KERNEL_SIGSET_SIZE);
{$else}
  epoll_wait := do_syscall(syscall_nr_epoll_wait, tsysparam(epfd),
    tsysparam(events), tsysparam(maxevents), tsysparam(timeout));
{$endif}
end;

function epoll_create1(flags: cint): cint;
begin
  epoll_create1 := do_syscall(syscall_nr_epoll_create1, tsysparam(flags));
end;

function epoll_pwait(epfd: cint; events: pepoll_event; maxevents, timeout: cint; sigmask: PSigSet): cint;
begin
  epoll_pwait := do_syscall(syscall_nr_epoll_pwait, tsysparam(epfd),
    tsysparam(events), tsysparam(maxevents), tsysparam(timeout), tsysparam(sigmask), KERNEL_SIGSET_SIZE);
end;

function capget(header:Puser_cap_header;data:Puser_cap_data):cint;

begin
  capget:=do_syscall(syscall_nr_capget,Tsysparam(header),Tsysparam(data));
end;

function capset(header:Puser_cap_header;data:Puser_cap_data):cint;

begin
  capset:=do_syscall(syscall_nr_capset,Tsysparam(header),Tsysparam(data));
end;

{$ifndef android}
// TODO: update also on non x86!
{$ifdef cpu86} // didn't update syscall_nr on others yet

function vmsplice (fdout: cInt; iov: PIOVec; count: size_t; flags: cuInt): cInt;
begin
  vmsplice := do_syscall(syscall_nr_vmsplice, TSysParam(fdout), TSysParam(iov),
    TSysParam(count), TSysParam(flags));
end;

function splice (fdin: cInt; offin: off64_t; fdout: cInt; offout: off64_t; len: size_t; flags: cuInt): cInt;
begin
  splice := do_syscall(syscall_nr_splice, TSysParam(fdin), TSysParam(@offin),
    TSysParam(fdout), TSysParam(@offout), TSysParam(len), TSysParam(flags));
end;

function tee(fd_in: cInt; fd_out: cInt; len: size_t; flags: cuInt): cInt;
begin
  tee := do_syscall(syscall_nr_tee, TSysParam(fd_in), TSysParam(fd_out),
                    TSysParam(len), TSysParam(flags));
end;

{$endif} // x86

function sync_file_range(fd: cInt; offset: off64_t; nbytes: off64_t; flags: cuInt): cInt;
begin
{$if defined(cpupowerpc) or defined(cpuarm) or defined(cpuxtensa)}
  sync_file_range := do_syscall(syscall_nr_sync_file_range2, TSysParam(fd), TSysParam(flags),
    TSysParam(hi(offset)), TSysParam(lo(offset)), TSysParam(hi(nbytes)), TSysParam(lo(nbytes)));
{$else}
{$if defined(cpupowerpc64)}
  sync_file_range := do_syscall(syscall_nr_sync_file_range2, TSysParam(fd), TSysParam(flags),
    TSysParam(offset), TSysParam(nbytes));
{$else}
{$ifdef cpu64}
  sync_file_range := do_syscall(syscall_nr_sync_file_range, TSysParam(fd), TSysParam(offset),
    TSysParam(nbytes), TSysParam(flags));
{$else}
  sync_file_range := do_syscall(syscall_nr_sync_file_range, TSysParam(fd), TSysParam(lo(offset)),
    TSysParam(hi(offset)), TSysParam(lo(nbytes)), TSysParam(hi(nbytes)), TSysParam(flags));
{$endif}
{$endif}
{$endif}
end;

{$endif android}

function fdatasync (fd: cint): cint;
begin
  fdatasync:=do_SysCall(syscall_nr_fdatasync, fd);
end;

{$ifndef android}

{$if defined(FPC_LINUX_SYSCALL_TIME64)}
{ futex_time64 expects a struct __kernel_timespec. With a 32 bit time_t,
  the timeout must be converted, but only for the operations which use it as
  a time, for the others it is a value (e.g. val2 of FUTEX_CMP_REQUEUE). }
function futex_time64(uaddr:pointer;op,val:cint;timeout:Ptimespec;addr2:pointer;val3:cint):cint;
{$ifndef FPC_TIME_BITS64}
const
  FUTEX_WAIT_BITSET_      = 9;
  FUTEX_WAIT_REQUEUE_PI_  = 11;
  FUTEX_LOCK_PI2_         = 13;
  FUTEX_PRIVATE_FLAG_     = 128;
  FUTEX_CLOCK_REALTIME_   = 256;
var
  kts : kernel_timespec;
{$endif FPC_TIME_BITS64}
begin
{$ifndef FPC_TIME_BITS64}
  case op and not(FUTEX_PRIVATE_FLAG_ or FUTEX_CLOCK_REALTIME_) of
    FUTEX_WAIT,FUTEX_LOCK_PI,FUTEX_WAIT_BITSET_,FUTEX_WAIT_REQUEUE_PI_,FUTEX_LOCK_PI2_:
      timeout:=Ptimespec(time64_ts_to_kts(timeout,kts));
  end;
{$endif FPC_TIME_BITS64}
  futex_time64:=do_syscall(syscall_nr_futex_time64,Tsysparam(uaddr),Tsysparam(op),Tsysparam(val),Tsysparam(timeout),
                           Tsysparam(addr2),Tsysparam(val3));
end;

function futex(uaddr:Pcint;op,val:cint;timeout:Ptimespec;addr2:Pcint;val3:cint):cint;{$ifdef SYSTEMINLINE}inline;{$endif}

begin
  futex:=futex_time64(uaddr,op,val,timeout,addr2,val3);
end;

function futex(var uaddr;op,val:cint;timeout:Ptimespec;var addr2;val3:cint):cint;{$ifdef SYSTEMINLINE}inline;{$endif}

begin
  futex:=futex_time64(@uaddr,op,val,timeout,@addr2,val3);
end;

function futex(var uaddr;op,val:cint;var timeout:Ttimespec;var addr2;val3:cint):cint;{$ifdef SYSTEMINLINE}inline;{$endif}

begin
  futex:=futex_time64(@uaddr,op,val,@timeout,@addr2,val3);
end;

function futex(uaddr:Pcint;op,val:cint;timeout:Ptimespec):cint;{$ifdef SYSTEMINLINE}inline;{$endif}

begin
  futex:=futex_time64(uaddr,op,val,timeout,nil,0);
end;

function futex(var uaddr;op,val:cint;timeout:Ptimespec):cint;{$ifdef SYSTEMINLINE}inline;{$endif}

begin
  futex:=futex_time64(@uaddr,op,val,timeout,nil,0);
end;

function futex(var uaddr;op,val:cint;var timeout:Ttimespec):cint;{$ifdef SYSTEMINLINE}inline;{$endif}

begin
  futex:=futex_time64(@uaddr,op,val,@timeout,nil,0);
end;

{$else defined(FPC_LINUX_SYSCALL_TIME64)}

function futex(uaddr:Pcint;op,val:cint;timeout:Ptimespec;addr2:Pcint;val3:cint):cint;{$ifdef SYSTEMINLINE}inline;{$endif}

begin
  futex:=do_syscall(syscall_nr_futex,Tsysparam(uaddr),Tsysparam(op),Tsysparam(val),Tsysparam(timeout),
                    Tsysparam(addr2),Tsysparam(val3));
end;

function futex(var uaddr;op,val:cint;timeout:Ptimespec;var addr2;val3:cint):cint;{$ifdef SYSTEMINLINE}inline;{$endif}

begin
  futex:=do_syscall(syscall_nr_futex,Tsysparam(@uaddr),Tsysparam(op),Tsysparam(val),Tsysparam(timeout),
                    Tsysparam(@addr2),Tsysparam(val3));
end;

function futex(var uaddr;op,val:cint;var timeout:Ttimespec;var addr2;val3:cint):cint;{$ifdef SYSTEMINLINE}inline;{$endif}

begin
  futex:=do_syscall(syscall_nr_futex,Tsysparam(@uaddr),Tsysparam(op),Tsysparam(val),Tsysparam(@timeout),
                    Tsysparam(@addr2),Tsysparam(val3));
end;

function futex(uaddr:Pcint;op,val:cint;timeout:Ptimespec):cint;{$ifdef SYSTEMINLINE}inline;{$endif}

begin
  futex:=do_syscall(syscall_nr_futex,Tsysparam(uaddr),Tsysparam(op),Tsysparam(val),Tsysparam(timeout));
end;

function futex(var uaddr;op,val:cint;timeout:Ptimespec):cint;{$ifdef SYSTEMINLINE}inline;{$endif}

begin
  futex:=do_syscall(syscall_nr_futex,Tsysparam(@uaddr),Tsysparam(op),Tsysparam(val),Tsysparam(timeout));
end;

function futex(var uaddr;op,val:cint;var timeout:Ttimespec):cint;{$ifdef SYSTEMINLINE}inline;{$endif}

begin
  futex:=do_syscall(syscall_nr_futex,Tsysparam(@uaddr),Tsysparam(op),Tsysparam(val),Tsysparam(@timeout));
end;

{$endif defined(FPC_LINUX_SYSCALL_TIME64)}

{$endif android}

{$else}

{Libc case.}
(*
function futex(uaddr:Pcint;op,val:cint;timeout:Ptimespec):cint;{$ifdef SYSTEMINLINE}inline;{$endif}

begin
  futex:=futex(uaddr,op,val,nil,nil,0);
end;

function futex(var uaddr;op,val:cint;timeout:Ptimespec):cint;{$ifdef SYSTEMINLINE}inline;{$endif}

begin
  futex:=futex(@uaddr,op,val,nil,nil,0);
end;

function futex(var uaddr;op,val:cint;var timeout:Ttimespec):cint;{$ifdef SYSTEMINLINE}inline;{$endif}

begin
  futex:=futex(@uaddr,op,val,@timeout,nil,0);
end;
*)
{$endif} // non-libc

{$if not defined(FPC_USE_LIBC) and not defined(android)}
{$if defined(cpui386) or defined(cpux86_64)}
{ does not exist as a wrapper in glibc, and exists only for x86 }
function modify_ldt(func:cint;p:pointer;bytecount:culong):cint;

begin
  modify_ldt:=do_syscall(syscall_nr_modify_ldt,Tsysparam(func),
                                               Tsysparam(p),
                                               Tsysparam(bytecount));
end;
{$endif}
{$endif}

{ FUTEX_OP is a macro, doesn't exist in libC as function}
function FUTEX_OP(op, oparg, cmp, cmparg: cint): cint; {$ifdef SYSTEMINLINE}inline;{$endif}
begin
  FUTEX_OP := ((op and $F) shl 28) or ((cmp and $F) shl 24) or ((oparg and $FFF) shl 12) or (cmparg and $FFF);
end;

{$ifndef FPC_USE_LIBC}
function inotify_init:cint;

begin
  inotify_init:=inotify_init1(0);
end;

function inotify_init1(flags:cint):cint;

begin
  inotify_init1:=do_SysCall(syscall_nr_inotify_init1,tsysparam(flags));
end;

function inotify_add_watch(fd:cint; name:PAnsiChar; mask:cuint32):cint;

begin
  inotify_add_watch:=do_SysCall(syscall_nr_inotify_add_watch,tsysparam(fd),tsysparam(name),tsysparam(mask));
end;

function inotify_rm_watch(fd:cint; wd:cint):cint;

begin
  inotify_rm_watch:=do_SysCall(syscall_nr_inotify_rm_watch,tsysparam(fd),tsysparam(wd));
end;

{$if defined(FPC_TIME_BITS64)}
{ timespec has the layout of struct __kernel_timespec }

function clock_getres(clk_id : clockid_t; res : ptimespec) : cint;

begin
  clock_getres:=do_SysCall(syscall_nr_clock_getres_time64,tsysparam(clk_id),tsysparam(res));
end;

function clock_gettime(clk_id : clockid_t; tp: ptimespec) : cint;

begin
  clock_gettime:=do_SysCall(syscall_nr_clock_gettime64,tsysparam(clk_id),tsysparam(tp));
end;

function clock_settime(clk_id : clockid_t; tp : ptimespec) : cint;

begin
  clock_settime:=do_SysCall(syscall_nr_clock_settime64,tsysparam(clk_id),tsysparam(tp));
end;

{$elseif defined(FPC_LINUX_SYSCALL_TIME64)}

function clock_getres(clk_id : clockid_t; res : ptimespec) : cint;
var
  kts : kernel_timespec;
begin
  if not assigned(res) then
    exit(do_SysCall(syscall_nr_clock_getres_time64,tsysparam(clk_id),tsysparam(nil)));
  clock_getres:=do_SysCall(syscall_nr_clock_getres_time64,tsysparam(clk_id),tsysparam(@kts));
  if (clock_getres=0) and not time64_kts_to_ts(kts,res) then
    clock_getres:=-1;
end;

function clock_gettime(clk_id : clockid_t; tp: ptimespec) : cint;
var
  kts : kernel_timespec;
begin
  if not assigned(tp) then
    exit(do_SysCall(syscall_nr_clock_gettime64,tsysparam(clk_id),tsysparam(nil)));
  clock_gettime:=do_SysCall(syscall_nr_clock_gettime64,tsysparam(clk_id),tsysparam(@kts));
  if (clock_gettime=0) and not time64_kts_to_ts(kts,tp) then
    clock_gettime:=-1;
end;

function clock_settime(clk_id : clockid_t; tp : ptimespec) : cint;
var
  kts : kernel_timespec;
begin
  clock_settime:=do_SysCall(syscall_nr_clock_settime64,tsysparam(clk_id),tsysparam(time64_ts_to_kts(tp,kts)));
end;

{$else}

function clock_getres(clk_id : clockid_t; res : ptimespec) : cint;

begin
  clock_getres:=do_SysCall(syscall_nr_clock_getres,tsysparam(clk_id),tsysparam(res));
end;

function clock_gettime(clk_id : clockid_t; tp: ptimespec) : cint;

begin
  clock_gettime:=do_SysCall(syscall_nr_clock_gettime,tsysparam(clk_id),tsysparam(tp));
end;

function clock_settime(clk_id : clockid_t; tp : ptimespec) : cint;

begin
  clock_settime:=do_SysCall(syscall_nr_clock_settime,tsysparam(clk_id),tsysparam(tp));
end;

{$endif}

function timer_create(clk_id : clockid_t; sevp : psigevent; timerid : ptimer_t) : cint;

begin
  timer_create:=do_SysCall(syscall_nr_timer_create,tsysparam(clk_id),tsysparam(sevp),tsysparam(timerid));
end;

{$if defined(FPC_TIME_BITS64)}
{ itimerspec has the layout of struct __kernel_itimerspec }

function timer_settime(timerid : timer_t; flags : cint; new_value : pitimerspec; old_value : pitimerspec) : cint;

begin
  timer_settime:=do_SysCall(syscall_nr_timer_settime64,tsysparam(timerid),tsysparam(flags),tsysparam(new_value),tsysparam(old_value));
end;

function timer_gettime(timerid : timer_t; curr_value : pitimerspec) : cint;

begin
  timer_gettime:=do_SysCall(syscall_nr_timer_gettime64,tsysparam(timerid),tsysparam(curr_value));
end;

{$elseif defined(FPC_LINUX_SYSCALL_TIME64)}

function timer_settime(timerid : timer_t; flags : cint; new_value : pitimerspec; old_value : pitimerspec) : cint;
var
  knew, kold : kernel_itimerspec;
  pknew : pkernel_itimerspec;
begin
  pknew:=nil;
  if assigned(new_value) then
    begin
      time64_ts_to_kts(@new_value^.it_interval,knew.it_interval);
      time64_ts_to_kts(@new_value^.it_value,knew.it_value);
      pknew:=@knew;
    end;
  timer_settime:=do_SysCall(syscall_nr_timer_settime64,tsysparam(timerid),tsysparam(flags),tsysparam(pknew),tsysparam(@kold));
  if (timer_settime=0) and assigned(old_value) then
    if not time64_kts_to_ts(kold.it_interval,@old_value^.it_interval) or
       not time64_kts_to_ts(kold.it_value,@old_value^.it_value) then
      timer_settime:=-1;
end;

function timer_gettime(timerid : timer_t; curr_value : pitimerspec) : cint;
var
  kcurr : kernel_itimerspec;
begin
  if not assigned(curr_value) then
    exit(do_SysCall(syscall_nr_timer_gettime64,tsysparam(timerid),tsysparam(nil)));
  timer_gettime:=do_SysCall(syscall_nr_timer_gettime64,tsysparam(timerid),tsysparam(@kcurr));
  if timer_gettime=0 then
    if not time64_kts_to_ts(kcurr.it_interval,@curr_value^.it_interval) or
       not time64_kts_to_ts(kcurr.it_value,@curr_value^.it_value) then
      timer_gettime:=-1;
end;

{$else}

function timer_settime(timerid : timer_t; flags : cint; new_value : pitimerspec; old_value : pitimerspec) : cint;

begin
  timer_settime:=do_SysCall(syscall_nr_timer_settime,tsysparam(timerid),tsysparam(flags),tsysparam(new_value),tsysparam(old_value));
end;

function timer_gettime(timerid : timer_t; curr_value : pitimerspec) : cint;

begin
  timer_gettime:=do_SysCall(syscall_nr_timer_gettime,tsysparam(timerid),tsysparam(curr_value));
end;

{$endif}

function timer_getoverrun(timerid : timer_t) : cint;

begin
  timer_getoverrun:=do_SysCall(syscall_nr_timer_getoverrun,tsysparam(timerid));
end;

function timer_delete(timerid : timer_t) : cint;

begin
  timer_delete:=do_SysCall(syscall_nr_timer_delete,tsysparam(timerid));
end;

function setregid(rgid,egid : uid_t): cint;

begin
{$ifdef FPC_LINUX_ID32_SYSCALLS}
  setregid:=do_syscall(syscall_nr_setregid32,rgid,egid);
{$else}
  setregid:=do_syscall(syscall_nr_setregid,rgid,egid);
{$endif}
end;

function setreuid(ruid,euid : uid_t): cint;
begin
{$ifdef FPC_LINUX_ID32_SYSCALLS}
  setreuid:=do_syscall(syscall_nr_setreuid32,ruid,euid);
{$else}
  setreuid:=do_syscall(syscall_nr_setreuid,ruid,euid);
{$endif}
end;


function statx(dfd: cint; filename: PAnsiChar; flags,mask: cuint; var buf: tstatx):cint;
begin
  statx:=do_syscall(syscall_nr_statx,TSysParam(dfd),TSysParam(filename),TSysParam(flags),TSysParam(mask),TSysParam(@buf));
end;

{ on 32 bit systems, we should use the 64 bit time calls }
{$if defined(FPC_LINUX_SYSCALL_TIME64)}
  { only the time64 system call, without fall back }
{$elseif (sizeof(time_t)<=4)}
  { mipsel-android doesn't have them as it is not part of newer android versions anymode }
  {$if not(defined(ANDROID) and defined(CPUMIPSEL))}
    {$define USE_TIME64}
  {$endif  not(defined(ANDROID) and defined(CPUMIPSEL))}
{$endif (sizeof(clong)<=4)}

Function utimensat(dfd: cint; path:PAnsiChar;const times:TTimespecArr;flags:cint):cint;
{$ifdef USE_TIME64}
var
  tsa: Array[0..1] of timespec;
{$endif USE_TIME64}
begin
{$if defined(FPC_LINUX_SYSCALL_TIME64)}
  utimensat:=do_syscall(syscall_nr_utimensat_time64,dfd,TSysParam(path),TSysParam(@times),TSysParam(flags));
{$elseif defined(USE_TIME64)}
  utimensat:=do_syscall(syscall_nr_utimensat_time64,dfd,TSysParam(path),TSysParam(@times),TSysParam(flags));
  if (utimensat>=0) or (fpgeterrno<>ESysENOSYS) then
    exit;
  { try 32 bit fall back }
  tsa[0].tv_sec := times[0].tv_sec;
  tsa[0].tv_nsec := times[0].tv_nsec;
  tsa[1].tv_sec := times[1].tv_sec;
  tsa[1].tv_nsec := times[1].tv_nsec;
  utimensat:=do_syscall(syscall_nr_utimensat,dfd,TSysParam(path),TSysParam(@tsa),TSysParam(flags));
{$else USE_TIME64}
  utimensat:=do_syscall(syscall_nr_utimensat,dfd,TSysParam(path),TSysParam(@times),TSysParam(flags));
{$endif USE_TIME64}
end;


Function futimens(fd: cint; const times:TTimespecArr):cint;
{$ifdef USE_TIME64}
var
  tsa: Array[0..1] of timespec;
{$endif USE_TIME64}
begin
{$if defined(FPC_LINUX_SYSCALL_TIME64)}
  futimens:=do_syscall(syscall_nr_utimensat_time64,fd,TSysParam(nil),TSysParam(@times),0);
{$elseif defined(USE_TIME64)}
  futimens:=do_syscall(syscall_nr_utimensat_time64,fd,TSysParam(nil),TSysParam(@times),0);
  if (futimens>=0) or (fpgeterrno<>ESysENOSYS) then
    exit;
  { try 32 bit fall back }
  tsa[0].tv_sec := times[0].tv_sec;
  tsa[0].tv_nsec := times[0].tv_nsec;
  tsa[1].tv_sec := times[1].tv_sec;
  tsa[1].tv_nsec := times[1].tv_nsec;
  futimens:=do_syscall(syscall_nr_utimensat,fd,TSysParam(nil),TSysParam(@tsa),0);
{$else USE_TIME64}
  futimens:=do_syscall(syscall_nr_utimensat,fd,TSysParam(nil),TSysParam(@times),0);
{$endif USE_TIME64}
end;

{$if defined(cpuriscv)}
function riscv_hwprobe(pairs:priscv_hwprobe; pair_count:size_t; cpusetsize:size_t; cpus:pdword; flags:dword):longint;
begin
  riscv_hwprobe:=do_syscall(syscall_nr_riscv_hwprobe,TSysParam(pairs),TSysParam(pair_count),TSysParam(cpusetsize),TSysParam(cpus),TSysParam(flags));
end;
{$endif defined(cpuriscv)}

{$endif not FPC_USE_LIBC}


end.

