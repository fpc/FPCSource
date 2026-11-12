{
  Socket level and socket options for Linux on PowerPC and PowerPC64 (arch/powerpc/include/uapi/asm/socket.h).
  See the file COPYING.FPC, included in this distribution, for details about the copyright.
}
         SOL_SOCKET  =   1;
         SO_DEBUG    =   1;
         SO_REUSEADDR=   2;
         SO_TYPE     =   3;
         SO_ERROR    =   4;
         SO_DONTROUTE=   5;
         SO_BROADCAST=   6;
         SO_SNDBUF   =   7;
         SO_RCVBUF   =   8;
         SO_KEEPALIVE=   9;
         SO_OOBINLINE=   10;
         SO_NO_CHECK =   11;
         SO_PRIORITY =   12;
         SO_LINGER   =   13;
         SO_BSDCOMPAT=   14;
         SO_REUSEPORT=   15;
         SO_RCVLOWAT=    16;
         SO_SNDLOWAT=    17;
{$if defined(FPC_TIME_BITS64) and defined(cpu32)}
{ With FPC_TIME_BITS64, timeval has 64 bit fields on 32 bit targets too. The
  old options use struct __kernel_old_timeval (2 x 32 bit), so the options
  with struct __kernel_sock_timeval (Linux 5.1) are needed, like glibc does
  with _TIME_BITS=64 (bits/socket-constants.h). powerpc uses the generic
  values for them (asm-generic/socket.h). }
         SO_RCVTIMEO=    66;   { SO_RCVTIMEO_NEW }
         SO_SNDTIMEO=    67;   { SO_SNDTIMEO_NEW }
{$else}
         SO_RCVTIMEO=    18;
         SO_SNDTIMEO=    19;
{$endif}
         SO_PASSCRED=    20;
         SO_PEERCRED=    21;

         SO_SECURITY_AUTHENTICATION      =   22;
         SO_SECURITY_ENCRYPTION_TRANSPORT=   23;
         SO_SECURITY_ENCRYPTION_NETWORK  =   24;

         SO_BINDTODEVICE=   25;

         SO_ATTACH_FILTER=  26;
         SO_DETACH_FILTER=  27;
         SO_PEERNAME     =  28;
{$if defined(FPC_TIME_BITS64) and defined(cpu32)}
         SO_TIMESTAMP    = 63;   { SO_TIMESTAMP_NEW, struct __kernel_sock_timeval }
{$else}
         SO_TIMESTAMP    = 29;
{$endif}
         SCM_TIMESTAMP   = SO_TIMESTAMP;
         SO_ACCEPTCONN   = 30;
         SO_SNDBUFFORCE           = 32;
         SO_RCVBUFFORCE           = 33;
         SO_PROTOCOL              = 38;
         SO_DOMAIN                = 39;
         SO_PEERSEC               = 31;
         SO_PASSSEC               = 34;
{$if defined(FPC_TIME_BITS64) and defined(cpu32)}
         SO_TIMESTAMPNS           = 64;   { SO_TIMESTAMPNS_NEW, struct __kernel_timespec }
{$else}
         SO_TIMESTAMPNS           = 35;
{$endif}
         SCM_TIMESTAMPNS          = SO_TIMESTAMPNS;
         SO_MARK                  = 36;
{$if defined(FPC_TIME_BITS64) and defined(cpu32)}
         SO_TIMESTAMPING          = 65;   { SO_TIMESTAMPING_NEW, struct scm_timestamping64 }
{$else}
         SO_TIMESTAMPING          = 37;
{$endif}
         SCM_TIMESTAMPING         = SO_TIMESTAMPING;
         SO_RXQ_OVFL              = 40;
         SO_WIFI_STATUS           = 41;
         SO_PEEK_OFF              = 42;
         SO_BUSY_POLL             = 46;
         SO_MAX_PACING_RATE       = 47;
         SO_ATTACH_BPF            = 50;
         SO_ATTACH_REUSEPORT_EBPF = 52;
         SO_COOKIE                = 57;
         SO_PEERGROUPS            = 59;
         SO_ZEROCOPY              = 60;
         SO_TXTIME                = 61;
         SO_BINDTOIFINDEX         = 62;
         SO_DETACH_REUSEPORT_BPF  = 68;
         SO_PREFER_BUSY_POLL      = 69;
         SO_NETNS_COOKIE          = 71;
         SO_BUF_LOCK              = 72;
         SO_RESERVE_MEM           = 73;
         SO_RCVMARK               = 75;
         SO_PASSPIDFD             = 76;
         SO_PEERPIDFD             = 77;
