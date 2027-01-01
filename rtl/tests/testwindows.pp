{ %PUNIT }
{ %TARGET=win32,win64,wince }
{ Runs the unit tests of Windows and Signals. }
program testwindows;

{$DEFINE TEST_WINDOWS}
{$I rtltest.inc}
