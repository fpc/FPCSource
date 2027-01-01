{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2001 by Free Pascal development team

    This file implements all the base types and limits required
    for a minimal POSIX compliant subset required to port the compiler
    to a new OS.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

{***********************************************************************}
{                       POSIX TYPE DEFINITIONS                          }
{***********************************************************************}

{ Introduced defines
    - fs32bit, should be on if libc only supports sizeof(off_t)=4
               we assume one typically compiles C applications with
               #define _FILE_OFFSET_BITS 64

All three tested systems (PPC,Alpha,2x i386) gave the same POSIX limits,
and all three 32-bit systems returned completely identical types too
(everything 32-bit except dev_t, which is assumed to be a result of devfs
introduction)
}
{$ifdef CPUSPARC}
  { define __USE_LARGEFILE64}
{$endif}

{$ifdef cpuriscv32}
  { needed by the unit unixtype, it does not include osdefs.inc }
  {$define FPC_TIME_BITS64}
{$endif cpuriscv32}

{$if defined(cpuaarch64)}
const
  __SIZEOF_PTHREAD_ATTR_T = 64;
  __SIZEOF_PTHREAD_MUTEXATTR_T = 8;
  __SIZEOF_PTHREAD_COND_T = 48;
  __SIZEOF_PTHREAD_CONDATTR_T = 8;
  __SIZEOF_PTHREAD_RWLOCK_T = 56;
  __SIZEOF_PTHREAD_RWLOCKATTR_T = 8;
  __SIZEOF_PTHREAD_BARRIER_T = 32;
  __SIZEOF_PTHREAD_BARRIERATTR_T = 8;
  __SIZEOF_SEM_T = 32;
{$elseif defined(CPU64)}
const
  __SIZEOF_PTHREAD_ATTR_T = 56;
  __SIZEOF_PTHREAD_MUTEXATTR_T = {$ifdef android}8{$else}4{$endif};
  __SIZEOF_PTHREAD_COND_T = 48;
  __SIZEOF_PTHREAD_CONDATTR_T = {$ifdef android}8{$else}4{$endif};
  __SIZEOF_PTHREAD_RWLOCK_T = 56;
  __SIZEOF_PTHREAD_RWLOCKATTR_T = 8;
  __SIZEOF_PTHREAD_BARRIER_T = 32;
  __SIZEOF_PTHREAD_BARRIERATTR_T = 4;
  __SIZEOF_SEM_T = 32;
{$else : not CPU64, i.e. CPU32}
const
  __SIZEOF_PTHREAD_ATTR_T = 36;
  __SIZEOF_PTHREAD_MUTEXATTR_T = 4;
  __SIZEOF_PTHREAD_COND_T = 48;
  __SIZEOF_PTHREAD_CONDATTR_T = 4;
  __SIZEOF_PTHREAD_RWLOCK_T = {$if defined(android)}40{$elseif defined(cpuriscv32)}48{$else}32{$endif};
  __SIZEOF_PTHREAD_RWLOCKATTR_T = 8;
  __SIZEOF_PTHREAD_BARRIER_T = 20;
  __SIZEOF_PTHREAD_BARRIERATTR_T = 4;
  __SIZEOF_SEM_T = 16;
{$endif CPU32}

{$I ctypes.inc}
{$packrecords c}

Type

    dev_t    = cuint64;         { used for device numbers      }
    TDev     = dev_t;
    pDev     = ^dev_t;

    kDev_t   = cushort;         // Linux has two different device conventions
    TkDev    = KDev_t;          // kernel and glibc. This is kernel.
    pkDev    = ^kdev_t;

    ino_t    = clong;           { used for file serial numbers }
    TIno     = ino_t;
    pIno     = ^ino_t;

    ino64_t  = cuint64;
    TIno64   = ino64_t;
    pIno64   = ^ino64_t;

{$ifdef cpu64}
    mode_t   = cint;         { used for file attributes     }
{$else cpu64}
    mode_t   = cuint32;      { used for file attributes     }
{$endif cpu64}
    TMode    = mode_t;
    pMode    = ^mode_t;

    nlink_t  = cuint32;         { used for link counts         }
    TnLink   = nlink_t;
    pnLink   = ^nlink_t;

{$if not defined(fs32bit)}
    off_t    = cint64;          { used for file sizes          }
{$else}
    off_t    = cint;
{$endif}
    TOff     = off_t;
    pOff     = ^off_t;

    off64_t  = cint64;
    TOff64   = off64_t;
    pOff64   = ^off64_t;

    pid_t    = cint;          { used as process identifier   }
    TPid     = pid_t;
    pPid     = ^pid_t;

{$ifdef cpu64}
    size_t   = cuint64;         { as defined in the C standard}
    ssize_t  = cint64;          { used by function for returning number of bytes }
    clock_t  = cuint64;
    time_t   = cint64;           { used for returning the time  }
{$else}
    size_t   = cuint32;         { as defined in the C standard}
    ssize_t  = cint32;          { used by function for returning number of bytes }
    clock_t  = culong;
{$ifdef FPC_TIME_BITS64}
    time_t   = cint64;          { 64 bit time_t, like _TIME_BITS=64 in glibc }
{$else FPC_TIME_BITS64}
    time_t   = clong;           { used for returning the time  }
{$endif FPC_TIME_BITS64}
{$endif}
    wint_t    = cint32;
    TSize     = size_t;
    pSize     = ^size_t;
    psize_t   = pSize;
    TSSize    = ssize_t;
    pSSize    = ^ssize_t;
    TClock    = clock_t;
    pClock    = ^clock_t;
    // TTime    = time_t;    // Not allowed in system unit, -> unixtype

    pTime     = ^time_t;
    ptime_t   = ^time_t;

    wchar_t   = cint32;
    pwchar_t  = ^wchar_t;

{$ifdef cpu64}
    uid_t    = cuint32;         { used for user ID type        }
    gid_t    = cuint32;         { used for group IDs           }
    ipc_pid_t = cint;
{$else cpu64}
    uid_t    = cuint32;         { used for user ID type        }
    gid_t    = cuint32;         { used for group IDs           }
{$ifdef cpumips}
    ipc_pid_t = cint;
{$else cpumips}
    ipc_pid_t = cushort;      // still 16-bit
{$endif cpumips}
{$endif cpu64}
    TUid     = uid_t;
    pUid     = ^uid_t;
    TGid     = gid_t;
    pGid     = ^gid_t;

    TIOCtlRequest = culong;

    socklen_t= cuint32;
    TSockLen = socklen_t;
    pSockLen = ^socklen_t;

  timeval     = record
                 tv_sec:time_t;
{$if defined(CPUSPARC64)}
                 tv_usec:cint;
{$elseif defined(FPC_TIME_BITS64) and not defined(CPU64)}
                 tv_usec:cint64;        { __suseconds64_t in glibc }
{$else}
                 tv_usec:clong;
{$endif}
                end;
  ptimeval    = ^timeval;
  TTimeVal    = timeval;

  timespec    = record
                 tv_sec   : time_t;
{$if defined(FPC_TIME_BITS64) and not defined(CPU64)}
                 { same layout as struct __kernel_timespec / glibc struct __timespec64 }
  {$ifdef ENDIAN_BIG}
                 __pad    : clong;
                 tv_nsec  : clong;
  {$else ENDIAN_BIG}
                 tv_nsec  : clong;
                 __pad    : clong;
  {$endif ENDIAN_BIG}
{$else}
                 tv_nsec  : clong;
{$endif}
                end;
  ptimespec   = ^timespec;
  TTimeSpec   = timespec;

  {$if defined(cpu64)}
  TStatfs = record
    fstype,            { File system type }
    bsize   : clong;    { Optimal block transfer size }
    blocks,            { Data blocks in system }
    bfree,             { free blocks in system }
    bavail,            { Available free blocks to non-root users }
    files,             { File nodes in system }
    ffree   : culong;             { Free file nodes in system }
    fsid    : array[0..1] of cint;          { File system ID }
    namelen : clong; { Maximum name length in system }
    frsize  : clong;
    flags   : clong;
    spare   : array [0..3] of clong; { For later use }
  end;
  {$elseif defined(cpumips) or defined(cpumipsel)}
  { struct statfs of the kernel (o32): frsize after bsize, bavail after ffree }
  TStatfs = record
    fstype,            { File system type }
    bsize,             { Optimal block transfer size }
    frsize  : clong;   { Fragment size }
    blocks,            { Data blocks in system }
    bfree,             { free blocks in system }
    files,             { File nodes in system }
    ffree,             { Free file nodes in system }
    bavail  : culong;  { Available free blocks to non-root users }
    fsid    : array[0..1] of cint;          { File system ID }
    namelen : clong;   { Maximum name length in system }
    flags   : clong;
    spare   : array [0..4] of clong; { For later use }
  end;
  {$else}
  TStatfs = record
    fstype,            { File system type }
    bsize   : cint;    { Optimal block transfer size }
    blocks,            { Data blocks in system }
    bfree,             { free blocks in system }
    bavail,            { Available free blocks to non-root users }
    files,             { File nodes in system }
    ffree   :
{$ifdef __USE_LARGEFILE64}
    culonglong;  { Free file nodes in system }
{$else}
    culong;  { Free file nodes in system }
{$endif}
    fsid    : array[0..1] of cint;          { File system ID }
    namelen,           { Maximum name length in system }
    frsize  : cint;
    flags   : cint;
    spare   : array [0..3] of cint; { For later use }
  end;
  {$endif}

{$ifndef cpu64}
  { struct statfs64 of the kernel and of the C library: the 64 bit counters are
    needed for file systems with 2^32 or more blocks or files, the statfs
    system call returns EOVERFLOW for them; used by fpStatFS64 and fpfStatFS64 }
{$if defined(cpui386) or defined(cpum68k)}
  { 64 bit integers are 4 byte aligned (2 on m68k), the structure has 84 bytes }
  {$packrecords 4}
{$endif}
  TStatfs64 = record
{$ifdef cpumips}
    fstype,
    bsize,
    frsize,
    __pad   : clong;
    blocks,
    bfree,
    files,
    ffree,
    bavail  : cuint64;
    fsid    : array[0..1] of cint;
    namelen,
    flags   : clong;
    spare   : array[0..4] of clong;
{$else cpumips}
    fstype,
    bsize   : clong;
    blocks,
    bfree,
    bavail,
    files,
    ffree   : cuint64;
    fsid    : array[0..1] of cint;
    namelen,
    frsize,
    flags   : clong;
    spare   : array[0..3] of clong;
{$endif cpumips}
  end;
{$if defined(cpui386) or defined(cpum68k)}
  {$packrecords c}
{$endif}
  PStatFS64 = ^TStatFS64;
{$endif not cpu64}
  PStatFS=^TStatFS;

  mbstate_value_t = record
    case byte of
      0: (__wch: wint_t);
      1: (__wchb: array[0..3] of AnsiChar);
  end;

  mbstate_t = record
    __count: cint;
    __value: mbstate_value_t;
  end;
  pmbstate_t = ^mbstate_t;

  pthread_t = culong;

  sched_param = record
    __sched_priority: cint;
  end;

  pthread_attr_t = record
    case byte of
      0 : (
             __size : array[0..__SIZEOF_PTHREAD_ATTR_T-1] of AnsiChar;
          );
      1 : (
             __align : clong;
          );
  end;

  _pthread_fastlock = record
    __status: clong;
    __spinlock: cint;
  end;

{$macro on}
{$define MUTEXTYPENAME := pthread_mutex_t}
{$i pmutext.inc}
{$undef MUTEXTYPENAME}
{$macro off}

  pthread_mutexattr_t = record
    case byte of
      0 : (
             __size : array[0..__SIZEOF_PTHREAD_MUTEXATTR_T-1] of AnsiChar;
          );
      1 : (
             __align : cint;
          );
  end;

  pthread_cond_t = record
    case byte of
      0 : (
             __size : array[0..__SIZEOF_PTHREAD_COND_T-1] of AnsiChar;
          );
      1 : (
             ___align : clonglong;
          );
  end;

  pthread_condattr_t = record
    case byte of
      0 : (
             __size : array[0..__SIZEOF_PTHREAD_CONDATTR_T-1] of AnsiChar;
          );
      1 : (
             __align : cint;
          );
  end;

  pthread_key_t = cuint;

type
  pthread_rwlock_t = record // should be 56 for 64-bit, 32 bytes for 32-bit mantis #21552
    case byte of
      0 : (
             __size : array[0..__SIZEOF_PTHREAD_RWLOCK_T-1] of AnsiChar;
          );
      1 : (
             __align : clong;
         );
  end;

  pthread_rwlockattr_t = record
    case byte of
      0 : (
             __size : array[0..__SIZEOF_PTHREAD_RWLOCKATTR_T-1] of AnsiChar;
          );
      1 : (
             __align : cint;
          );
  end;

  sem_t = record
    case byte of
      0 : (
             __size : array[0..__SIZEOF_SEM_T-1] of AnsiChar;
          );
      1 : (
             __align : clonglong;
          );
  end;



CONST
    _PTHREAD_MUTEX_TIMED_NP      = 0;
    _PTHREAD_MUTEX_RECURSIVE_NP  = 1;
    _PTHREAD_MUTEX_ERRORCHECK_NP = 2;
    _PTHREAD_MUTEX_ADAPTIVE_NP   = 3;

    _PTHREAD_MUTEX_NORMAL     = _PTHREAD_MUTEX_TIMED_NP;
    _PTHREAD_MUTEX_RECURSIVE  = _PTHREAD_MUTEX_RECURSIVE_NP;
    _PTHREAD_MUTEX_ERRORCHECK = _PTHREAD_MUTEX_ERRORCHECK_NP;
    _PTHREAD_MUTEX_DEFAULT    = _PTHREAD_MUTEX_NORMAL;
    _PTHREAD_MUTEX_FAST_NP    = _PTHREAD_MUTEX_ADAPTIVE_NP;


   { System limits, POSIX value in parentheses, used for buffer and stack allocation }
   { took idefix' values}

    ARG_MAX        = 131072;   {4096}  { Maximum number of argument size     }
    NAME_MAX       = 255;      {14}    { Maximum number of bytes in filename }
    PATH_MAX       = 4095;     {255}   { Maximum number of bytes in pathname }
    SYS_NMLN       = 65;
{$ifdef FPC_USE_LIBC}
   SIG_MAXSIG      = 1024;      // highest signal version
{$else}
  {$ifdef cpumips}
   SIG_MAXSIG      = 1024;      // highest signal version
  {$else not cupmips}
   SIG_MAXSIG      = 128;       // highest signal version
  {$endif not cpumips}
{$endif}

 { For getting/setting priority }
  Prio_Process = 0;
  Prio_PGrp    = 1;
  Prio_User    = 2;


