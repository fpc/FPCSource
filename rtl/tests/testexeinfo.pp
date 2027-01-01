{ %PUNIT }
{ %TARGET=linux }
{ %OPT=-gw -Xg -k--build-id }
{ Runs the unit tests of ExeInfo, which need separate debug info and a build-id. }
program testexeinfo;

{$DEFINE TEST_EXEINFO}
{$I rtltest.inc}
