{ %PUNIT }
{ %FILES=CollationTest_NON_IGNORABLE_SHORT.txt CollationTest_SHIFTED_SHORT.txt }
{ Runs the unit tests of FPWideString, with FPWideString as the widestring manager. }
program testfpwidestring;

{$DEFINE TEST_FPWIDESTRING}
{$I rtltest.inc}
