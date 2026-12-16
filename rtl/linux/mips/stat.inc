{
    This file is part of the Free Pascal run time library.

    Copyright (c) 1999-2003 by Jonas Maebe,
    member of the Free Pascal development team.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

  { struct stat64 of the kernel (o32), used by the stat64, fstat64 and lstat64
    system calls; the times are a long like in the kernel, also with
    FPC_TIME_BITS64 }
  Stat = Record
    st_dev     : culong;
    st_pad0    : array[0..2] of culong;
    st_ino     : culonglong;
    st_mode    : mode_t;
    st_nlink   : nlink_t;
    st_uid     : uid_t;
    st_gid     : gid_t;
    st_rdev    : culong;
    st_pad1    : array[0..2] of culong;
    st_size    : clonglong;
    st_atime   : clong;
    st_atime_nsec : culong;
    st_mtime   : clong;
    st_mtime_nsec : culong;
    st_ctime   : clong;
    st_ctime_nsec : culong;
    st_blksize : culong;
    __pad4     : culong;
    st_blocks  : clonglong;
    st_pad5    : array[0..13] of cint;
  end;
