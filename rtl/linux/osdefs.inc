{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2002 Marco van de Voort
    member of the Free Pascal development team.

    Target dependent defines used when compiling the baseunix unit

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

{$ifndef cpux86_64}
  {$define usestime}              // Use stime() syscall instead of settimeofday
{$endif}
{$define oldreaddir}            // Keep using readdir system call instead
                                // of userland getdents stuff.
{$define usedomain}             // Allow uname with "domain" entry.
                                // (which is a GNU extension)
{$ifdef FPC_USE_LIBC}
  {$define usegetcwd}
  {$if not defined(cpux86) and not defined(cpux86_64)}
  {$linklib m}
  {$endif}
{$endif}

{$if defined(cpupowerpc) or defined(cpupowerpc64) or
  defined(cpui386) or
  defined(cpum68k) or
  (defined(cpuarm) and defined(FPC_ABI_EABI))}
  {$define HAS_UGETRLIMIT}
{$endif}

{$if (defined(cpuarm) and defined(FPC_ABI_EABI))}
  {$define FPC_USEGETTIMEOFDAY}
  {$undef usestime}

  {$define NO_SYSCALL_TIME}
  {$define NO_SYSCALL_UMOUNT}
  {$define NO_SYSCALL_STIME}
  {$define NO_SYSCALL_ALARM}
  {$define NO_SYSCALL_UTIME}
  {$define NO_SYSCALL_GETRLIMIT}
  {$define NO_SYSCALL_SELECT}
  {$define NO_SYSCALL_READDIR}
  {$define NO_SYSCALL_MMAP}
  {$define NO_SYSCALL_SOCKETCALL}
  {$define NO_SYSCALL_SYSCALL}
  {$define NO_SYSCALL_IPC}
{$endif}

{$ifndef cpu64}
  {$define use_prlimit64}       // FpGetRLimit/FpSetRLimit use the prlimit64 syscall
{$endif}

{$ifdef CPUARM}
{$define WAIT4}
{$endif CPUARM}

{$ifdef CPUx86_64}
{$define WAIT4}
{$endif CPUx86_64}

{$ifdef CPUSPARCGEN}
{$define WAIT4}
{$endif CPUSPARCGEN}

{$ifdef cpui386}
{$define OLDMMAP}
{$endif cpui386}

{$ifdef cpum68k}
{$define OLDMMAP}
{$endif cpum68k}

{$ifdef cpuarm}
  {$ifdef FPC_ABI_EABI}
    {$define MMAP2}
  {$else FPC_ABI_EABI}
    {$define OLDMMAP}
  {$endif FPC_ABI_EABI}
{$endif cpuarm}

{$ifdef cpuaarch64}
  {$define generic_linux_syscalls}
  {$undef usestime}
  {$define userenameat}
{$endif cpuaarch64}

{$ifdef cpusparc64}
  {$define FPC_USEGETTIMEOFDAY}
{$endif cpusparc64}

{$ifdef cpuriscv32}
  { Linux has neither the system calls with a 32 bit time_t, nor stat and wait4,
    and the offset of mmap is given in units of 4096 bytes }
  {$define generic_linux_syscalls}
  {$define use_statx_syscall}
  {$define use_waitid_syscall}
  {$define FPC_TIME_BITS64}
  {$define MMAP2}
  {$undef usestime}
{$endif cpuriscv32}

{$ifdef cpuriscv64}
  {$define generic_linux_syscalls}
  {$undef usestime}
{$endif cpuriscv64}

{$ifdef cpuxtensa}
  {$define FPC_USEGETTIMEOFDAY}
  {$define MMAP2}
  {$define WAIT4}
  {$undef usestime}
{$endif cpuxtensa}


{$ifdef android}
  {$define generic_linux_syscalls}
  {$ifdef cpuarm}
    {$define NO_SYSCALL_PSELECT6}
    {$define NO_SYSCALL_PPOLL}
  {$endif cpuarm}
  { riscv64 has only renameat2 }
  {$ifndef cpuriscv64}
    {$define userenameat}
  {$endif cpuriscv64}
  {$undef usestime}
  {$undef OLDMMAP}
  {$ifndef cpu64}
    {$define MMAP2}
  {$endif}
{$endif android}

{$ifdef cpuloongarch64}
  {$define generic_linux_syscalls}
  {$define use_statx_syscall}
  {$define use_prlimit64}
  {$undef usestime}
{$endif cpuloongarch64}

{ use the system calls with 32-bit user and group ids instead of the 16-bit ones }
{$if (defined(cpui386) or defined(cpuarm) or defined(cpum68k) or defined(cpusparc32)) and not defined(android)}
  {$define FPC_LINUX_ID32_SYSCALLS}
{$endif}

{ Year 2038 support for 32 bit targets, both switches are off by default:

  FPC_LINUX_SYSCALL_TIME64: use the *_time64 system calls (Linux 5.1 or later)
    instead of the old ones with a 32 bit time_t. The public types are not
    changed, values which do not fit into them are reported by EOVERFLOW.
    The RTL does not fall back to the old system calls, so Linux 5.1 is required.

  FPC_TIME_BITS64: time_t and all types based on it (timespec, timeval, ...)
    are 64 bit, like _TIME_BITS=64 in glibc. Implies FPC_LINUX_SYSCALL_TIME64.
    Code linked against libc (cthreads, ...) uses the 64 bit time entry points
    of glibc, so glibc 2.34 or later is required. All units, also the ones of
    the packages, must be compiled with the same setting.

  On 64 bit targets time_t is always 64 bit, so both switches have no effect.
  On riscv32 it is always 64 bit as well, the RTL defines FPC_TIME_BITS64 itself.
  It must not be given on the command line there: glibc has only the normal names
  of the functions using time_t. }
{$ifdef cpu64}
  {$undef FPC_TIME_BITS64}
  {$undef FPC_LINUX_SYSCALL_TIME64}
{$endif cpu64}

{$ifdef FPC_TIME_BITS64}
  {$define FPC_LINUX_SYSCALL_TIME64}
  {$ifdef FPC_USE_LIBC}
    {$error FPC_TIME_BITS64 is not yet supported together with FPC_USE_LIBC}
  {$endif FPC_USE_LIBC}
{$endif FPC_TIME_BITS64}

{ with FPC_USE_LIBC, the RTL does not do system calls itself }
{$ifdef FPC_USE_LIBC}
  {$undef FPC_LINUX_SYSCALL_TIME64}
{$endif FPC_USE_LIBC}
