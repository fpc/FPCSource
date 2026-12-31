unit utcNullStream;

{$mode objfpc}{$H+}

interface

procedure RegisterTests;

implementation

uses
  Classes, SysUtils, punit, NullStream;

var
  Stream: TNullStream;

function Setup: TTestString;
begin
  Result := '';
  Stream := TNullStream.Create;
end;

function TearDown: TTestString;
begin
  Result := '';
  FreeAndNil(Stream);
end;

function TestWrite: TTestString;
var
  Buffer: array[0..19] of Byte;
begin
  Result := '';
  AssertEquals('Result of the first write', 10, Stream.Write(Buffer, 10));
  AssertEquals('Result of the second write', 20, Stream.Write(Buffer, 20));
  AssertEquals('Position', 30, Stream.Position);
  AssertEquals('Size', 30, Stream.Size);
end;

function TestSeek: TTestString;
begin
  Result := '';
  Stream.Size := 30;
  AssertEquals('From the beginning', 5, Stream.Seek(5, soBeginning));
  AssertEquals('From the current position', 8, Stream.Seek(3, soCurrent));
  AssertEquals('No move', 8, Stream.Seek(0, soCurrent));
  AssertEquals('To the end', 30, Stream.Seek(0, soEnd));
  AssertEquals('From the end', 20, Stream.Seek(-10, soEnd));
  AssertEquals('Position', 20, Stream.Position);
end;

procedure RegisterTests;
begin
  AddSuite('TNullStreamTests', @Setup, @TearDown, nil, True);
  AddTest('TestWrite', @TestWrite, 'TNullStreamTests');
  AddTest('TestSeek', @TestSeek, 'TNullStreamTests');
end;

end.
