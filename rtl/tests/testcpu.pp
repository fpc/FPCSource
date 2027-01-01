{ %PUNIT }
{ %CPU=i386,x86_64 }
{ %SKIPTARGET=os2,emx,netware }
{ Runs the unit tests of CPU. }
program testcpu;

{$DEFINE TEST_CPU}
{$I rtltest.inc}
