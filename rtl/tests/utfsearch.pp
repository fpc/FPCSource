{
    This file is part of the Free Pascal test suite.
    Copyright (c) 1999-2003 by the Free Pascal development team.

    Test for possible bugs in Dos.FSearch

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$mode objfpc}

unit utfsearch;

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  TP.DOS;
{$ELSE FPC_DOTTEDUNITS}
uses
  Dos;
{$ENDIF FPC_DOTTEDUNITS}

const
  TestDir: string = 'TESTDIR';
  TestFile: string = 'testfile';
  {$IFDEF MACOS}
  RelPathPrefix = ':';
  {$ELSE}
  RelPathPrefix = '';
  {$ENDIF}

Function DoTestFSearch : TTestString;

var
  R,S: string;
  F: file;

begin
  Result:='';
  S := FSearch (TestDir, '');
  If not AssertEquals('FSearch should only find files, not directories!!','',S) then exit;
  // Create test file
  Assign (F, RelPathPrefix + TestDir + DirectorySeparator + TestFile);
  Rewrite (F);
  Close (F);
  S:=FSearch (TestFile, TestDir);
  // expected result
  R:=RelPathPrefix + TestDir + DirectorySeparator + TestFile;
  If not AssertEquals('FSearch didn''t find the test file!!',R,S) then exit;
  S:=FSearch (TestFile, 'nosuchdir;' + TestDir);
  If not AssertEquals('Second directory of a list',R,S) then exit;
end;

Function TestFSearch : TTestString;

var
  F: file;

begin
  MkDir (TestDir);
  Result:=DoTestFSearch;
  // Clean up
{$i-}
  Assign (F, RelPathPrefix + TestDir + DirectorySeparator + TestFile);
  Erase (F);
  RmDir (TestDir);
{$i+}
end;

Function TestFSearchMask : TTestString;

begin
  Result:='';
  if not AssertEquals('Mask for all files','',FSearch(AllFilesMask,DirectorySeparator)) then exit;
  if not AssertEquals('Mask for one character','',FSearch('?',DirectorySeparator)) then exit;
  AssertEquals('Empty name','',FSearch('',DirectorySeparator));
end;

Function TestFSearchCurrentDir : TTestString;

const
  FileName = 'dfsearch.tmp';

var
  F : Text;
  FullName : String;

begin
  Result:='';
  Assign(F,FileName);
  Rewrite(F);
  Close(F);
  FullName:=FExpand(FileName);
  if AssertEquals('File in the current directory',FileName,FSearch(FileName,DirectorySeparator)) then
    if AssertEquals('Full name without directories',FullName,FSearch(FullName,'')) then
      AssertEquals('Full name with a directory',FullName,FSearch(FullName,DirectorySeparator+'nosuchdirectory'));
  Erase(F);
end;

begin
  AddTest('TestFSearchMask',@TestFSearchMask,EnsureSuite('Dos'));
  AddTest('TestFSearchCurrentDir',@TestFSearchCurrentDir,EnsureSuite('Dos'));
  AddTest('TestFSearch',@TestFsearch,EnsureSuite('Dos'));
end.
