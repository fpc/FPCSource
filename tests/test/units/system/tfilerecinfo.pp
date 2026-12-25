{ Functions that return the information in the Text and File records }
program tfilerecinfo;

{$mode objfpc}{$H+}

const
  TestName = 'tfilerecinfo.tmp';

var
  t: Text;
  f: File;
  b: file of LongInt;
  lBuf: array[0..1023] of Byte;

// Stops the program with an error if aOK is False
procedure Check(aOK: Boolean; const aMessage: string);

begin
  if aOK then
    exit;
  Writeln('FAIL: ', aMessage);
  Halt(1);
end;


begin
  Assign(t, TestName);
  Check(GetAssignedFileName(t, False) = TestName, 'text: name field');
  Check(GetAssignedFileName(t, True) = TestName, 'text: complete name');
  Check(GetFileOpenMode(t) = fmClosed, 'text: mode after Assign');
  Check(not IsFileOpen(t), 'text: not open after Assign');
  Check(GetFileUserData(t) = @TextRec(t).UserData, 'text: user data');
  SetTextLineEnding(t, #13#10);
  Check(GetTextLineEnding(t) = #13#10, 'text: line ending');
  Check(GetTextBufSize(t) = TextRecBufSize, 'text: default buffer size');
  SetTextBuf(t, lBuf, SizeOf(lBuf));
  Check(GetTextBufSize(t) = SizeOf(lBuf), 'text: buffer size after SetTextBuf');
  Rewrite(t);
  Check(GetFileOpenMode(t) = fmOutput, 'text: mode after Rewrite');
  Check(IsFileOpen(t), 'text: open after Rewrite');
  Close(t);
  Check(GetFileOpenMode(t) = fmClosed, 'text: mode after Close');
  Reset(t);
  Check(GetFileOpenMode(t) = fmInput, 'text: mode after Reset');
  Close(t);
  Check(not IsFileOpen(t), 'text: not open after Close');
  Check(GetAssignedFileName(t, True) = TestName, 'text: short name after Close');

  Assign(f, TestName);
  Check(GetAssignedFileName(f, False) = TestName, 'untyped: name field');
  Check(GetAssignedFileName(f, True) = TestName, 'untyped: complete name');
  Check(not IsFileOpen(f), 'untyped: not open after Assign');
  Check(GetFileUserData(f) = @FileRec(f).UserData, 'untyped: user data');
  Rewrite(f, 16);
  Check(IsFileOpen(f), 'untyped: open after Rewrite');
  Check(GetFileRecSize(f) = 16, 'untyped: record size');
  Close(f);
  Check(GetFileOpenMode(f) = fmClosed, 'untyped: mode after Close');

  Assign(b, TestName);
  Check(GetAssignedFileName(b, True) = TestName, 'typed: complete name');
  Rewrite(b);
  Check(IsFileOpen(b), 'typed: open after Rewrite');
  Check(GetFileRecSize(b) = SizeOf(LongInt), 'typed: record size');
  Close(b);
  Erase(b);

  Assign(t, StringOfChar('x', 300));
  Check(Length(GetAssignedFileName(t, True)) = 300, 'text: length of a long complete name');
  Check(Length(GetAssignedFileName(t, False)) = 255, 'text: length of the name field for a long name');
  Assign(f, StringOfChar('x', 300));
  Check(Length(GetAssignedFileName(f, True)) = 300, 'untyped: length of a long complete name');
  Check(Length(GetAssignedFileName(f, False)) = 255, 'untyped: length of the name field for a long name');
  Writeln('OK');
end.
