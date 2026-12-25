{ %target=linux,freebsd,openbsd,netbsd,dragonfly,darwin,solaris,haiku }
{ Assign, Reset, Rewrite, Append, Close, Erase and Rename with file names longer than 255 characters }
program tlongfile;

{$mode objfpc}{$H+}
{$I-}

uses
{$ifdef unix}
  {$ifdef darwin}iosxwstr{$else}cwstring{$endif},
{$endif}
  SysUtils;

var
  lBase, lDir, lDir1, lName, lNewName: string;

// Stops the program with an error if aOK is False
procedure Check(aOK: Boolean; const aMessage: string);

begin
  if aOK then
    exit;
  Writeln('FAIL: ', aMessage);
  Halt(1);
end;


// Checks the pending IO result
procedure CheckIO(aExpected: Integer; const aMessage: string);

var
  lRes: Integer;

begin
  lRes := IOResult;
  Check(lRes = aExpected, aMessage + ': IOResult is ' + IntToStr(lRes) + ', expected ' + IntToStr(aExpected));
end;


// Tests a text file with name aName, aIsLong tells whether the name exceeds the record field
procedure TestText(const aName, aNewName: string; aIsLong: Boolean);

var
  t: Text;
  s: string;
  lReopen: Integer;

begin
  if aIsLong then
    lReopen := 102
  else
    lReopen := 0;
  Assign(t, aName);
  Check(GetFullName(t) = UnicodeString(aName), 'text: full name after Assign');
  Rewrite(t);
  CheckIO(0, 'text: Rewrite');
  Check(FileExists(aName), 'text: Rewrite creates the named file');
  Writeln(t, 'one');
  Reset(t);
  CheckIO(0, 'text: Reset on an open file');
  Readln(t, s);
  CheckIO(0, 'text: Readln');
  Check(s = 'one', 'text: content after Reset on an open file');
  Append(t);
  CheckIO(0, 'text: Append on an open file');
  Writeln(t, 'two');
  Close(t);
  CheckIO(0, 'text: Close');
  if aIsLong then
    Check(GetFullName(t) = '', 'text: full name is empty after Close')
  else
    Check(GetFullName(t) = UnicodeString(aName), 'text: short name is kept after Close');
  Reset(t);
  CheckIO(lReopen, 'text: Reset after Close');
  if not aIsLong then
    Close(t);
  Append(t);
  CheckIO(lReopen, 'text: Append after Close');
  if not aIsLong then
    Close(t);
  if aIsLong then
  begin
    Rewrite(t);
    CheckIO(102, 'text: Rewrite after Close');
    Close(t);
    CheckIO(103, 'text: second Close');
    Rename(t, aNewName);
    CheckIO(102, 'text: Rename after Close');
    Erase(t);
    CheckIO(102, 'text: Erase after Close');
    Check(FileExists(aName), 'text: file is still there');
    Assign(t, aName);
  end;
  Rename(t, aNewName);
  CheckIO(0, 'text: Rename');
  Check(FileExists(aNewName) and not FileExists(aName), 'text: Rename moves the named file');
  Check(GetFullName(t) = UnicodeString(aNewName), 'text: full name after Rename');
  Reset(t);
  CheckIO(0, 'text: Reset after Rename');
  Readln(t, s);
  Check(s = 'one', 'text: first line after Rename');
  Readln(t, s);
  Check(s = 'two', 'text: second line after Rename');
  Close(t);
  CheckIO(0, 'text: Close after Rename');
  Assign(t, aNewName);
  Erase(t);
  CheckIO(0, 'text: Erase');
  Check(not FileExists(aNewName), 'text: Erase removes the named file');
end;


// Tests an untyped file with name aName, aIsLong tells whether the name exceeds the record field
procedure TestUntyped(const aName, aNewName: string; aIsLong: Boolean);

var
  f: File;
  b: Byte;

begin
  Assign(f, UnicodeString(aName));
  Rewrite(f, 1);
  CheckIO(0, 'untyped: Rewrite');
  Check(FileExists(aName), 'untyped: Rewrite creates the named file');
  b := 42;
  BlockWrite(f, b, 1);
  Reset(f, 1);
  CheckIO(0, 'untyped: Reset on an open file');
  b := 0;
  BlockRead(f, b, 1);
  Check(b = 42, 'untyped: content after Reset on an open file');
  Close(f);
  CheckIO(0, 'untyped: Close');
  Reset(f, 1);
  if aIsLong then
  begin
    CheckIO(102, 'untyped: Reset after Close');
    Check(GetFullName(f) = '', 'untyped: full name is empty after Close');
    Rewrite(f, 1);
    CheckIO(102, 'untyped: Rewrite after Close');
    Rename(f, aNewName);
    CheckIO(102, 'untyped: Rename after Close');
    Erase(f);
    CheckIO(102, 'untyped: Erase after Close');
    Assign(f, aName);
  end
  else
  begin
    CheckIO(0, 'untyped: Reset after Close');
    Close(f);
  end;
  Rename(f, UnicodeString(aNewName));
  CheckIO(0, 'untyped: Rename');
  Check(FileExists(aNewName) and not FileExists(aName), 'untyped: Rename moves the named file');
  Erase(f);
  CheckIO(0, 'untyped: Erase');
  Check(not FileExists(aNewName), 'untyped: Erase removes the named file');
end;


// Tests a typed file with name aName
procedure TestTyped(const aName: string);

var
  f: file of LongInt;
  i: LongInt;

begin
  Assign(f, aName);
  Rewrite(f);
  CheckIO(0, 'typed: Rewrite');
  Check(FileExists(aName), 'typed: Rewrite creates the named file');
  Write(f, 1234);
  Reset(f);
  CheckIO(0, 'typed: Reset on an open file');
  Read(f, i);
  Check(i = 1234, 'typed: content after Reset on an open file');
  Close(f);
  CheckIO(0, 'typed: Close');
  Reset(f);
  CheckIO(102, 'typed: Reset after Close');
  Assign(f, aName);
  Erase(f);
  CheckIO(0, 'typed: Erase');
  Check(not FileExists(aName), 'typed: Erase removes the named file');
end;


begin
  lBase := IncludeTrailingPathDelimiter(GetTempDir(False)) + 'tlongfile' + IntToStr(GetProcessID);
  lDir1 := lBase + DirectorySeparator + StringOfChar('d', 130);
  lDir := lDir1 + DirectorySeparator + StringOfChar('e', 130);
  Check(ForceDirectories(lDir), 'create the test directories');
  lName := lDir + DirectorySeparator + StringOfChar('f', 100);
  lNewName := lDir + DirectorySeparator + StringOfChar('g', 110);
  TestText(lName, lNewName, True);
  TestUntyped(lName, lNewName, True);
  TestTyped(lName);
  lName := lBase + DirectorySeparator + 'short1.txt';
  lNewName := lBase + DirectorySeparator + 'short2.txt';
  TestText(lName, lNewName, False);
  TestUntyped(lName, lNewName, False);
  // 153 two-byte characters: longer than 255 bytes, shorter than 255 UTF-16 code units
  lName := lBase + DirectorySeparator;
  while Length(UTF8Decode(lName)) < Length(lBase) + 100 do
    lName := lName + #$C3#$A9;
  lNewName := lBase + DirectorySeparator + 'short3.txt';
  if DefaultFileSystemCodePage = CP_UTF8 then
    TestText(lName, lNewName, False);
  RmDir(lDir);
  RmDir(lDir1);
  RmDir(lBase);
  CheckIO(0, 'remove the test directories');
  Writeln('OK');
end.
