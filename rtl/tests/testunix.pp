{ %PUNIT }
{ %TARGET=linux,android,darwin,freebsd,netbsd,openbsd,dragonfly,solaris,aix,haiku,beos }
{ Runs the unit tests of Unix, Unix98PTY and UnixCP. }
program testunix;

{$DEFINE TEST_UNIX}
{$I rtltest.inc}
