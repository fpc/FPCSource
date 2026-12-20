{ %TARGET=linux,win32,win64,darwin }
{ A reserve of 3 entries: every raise pattern while GetMem fails by run time error 203 and TryGetMem returns nil. }
program texcres5;

{$mode objfpc}

uses
  SysUtils, uexcres;

const
  cMode = fmRunError;
  cWithTryGetMem = True;

{$i iexcres.inc}
