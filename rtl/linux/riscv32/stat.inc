{
    This file is part of the Free Pascal run time library.
    Copyright (c) 1999-2000 by Jonas Maebe, (c) 2005 Thomas Schatzl,
    members of the Free Pascal development team.

    Contains the definition of the stat type for the PowerPC64 platform.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

{ This structure was adapted from

    include/uapi/asm-generic/stat.h

  in Linux 4.0, but with 64 bit fields like struct stat of glibc. The kernel
  has only statx on this target, see cp_new_stat.inc.
}

{$PACKRECORDS C}
  stat = record
    case integer of
    0 : (
      st_dev        : cUInt64;
      st_ino        : cUInt64;
      st_mode       : cUInt;
      st_nlink      : cUInt;
      st_uid        : cUInt;
      st_gid        : cUInt;
      st_rdev       : cUInt64;
      __pad1a       : cUInt64;
      st_size       : cInt64;
      st_blksize    : cInt;
      __pad2a       : cInt;
      st_blocks     : cInt64;
      st_atime      : cInt64;
      st_atime_nsec : cUInt64;
      st_mtime      : cInt64;
      st_mtime_nsec : cUInt64;
      st_ctime      : cInt64;
      st_ctime_nsec : cUInt64;
      __unused4a    : cUInt;
      __unused5a    : cUInt;
      );
    1 : (
      dev           : cUInt64 deprecated;
      ino           : cUInt64 deprecated;
      mode          : cUInt deprecated;
      nlink         : cUInt deprecated;
      uid           : cUInt deprecated;
      gid           : cUInt deprecated;
      rdev          : cUInt64 deprecated;
      __pad1b       : cUInt64 deprecated;
      size          : cInt64 deprecated;
      blksize       : cInt deprecated;
      __pad2b       : cInt deprecated;
      blocks        : cInt64 deprecated;
      atime         : cInt64 deprecated;
      atime_nsec    : cUInt64 deprecated;
      mtime         : cInt64 deprecated;
      mtime_nsec    : cUInt64 deprecated;
      ctime         : cInt64 deprecated;
      ctime_nsec    : cUInt64 deprecated;
      __unused4b    : cUInt deprecated;
      __unused5b    : cUInt deprecated;
      );
  end;
