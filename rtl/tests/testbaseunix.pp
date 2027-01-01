{ %PUNIT }
{ %TARGET=linux,android,darwin,freebsd,netbsd,openbsd,dragonfly,solaris,aix,haiku,beos }
{ Runs the unit tests of BaseUnix and UnixType. }
program testbaseunix;

{$DEFINE TEST_BASEUNIX}
{$I rtltest.inc}
