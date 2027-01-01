{ %PUNIT }
{ %SKIPTARGET=go32v2,msdos }
{ Runs the unit tests of System. }
program testsystem;

{$DEFINE TEST_SYSTEM}
{$I rtltest.inc}
