{
  Tests the luaL_Buffer routines of the lauxlib unit.
  Needs the Lua 5.1 library at run time.
}
program tlauxbuffer;

{$mode objfpc}{$H+}

uses
  lua, lauxlib;

const
  cGuard = $5A;
  cCount = 3 * LUAL_BUFFERSIZE + 17;

type
  TGuardedBuffer = record
    Buffer: luaL_Buffer;
    Guard: array[0..8191] of Byte;
  end;

var
  lL: Plua_State;
  lB: TGuardedBuffer;
  lExpected, lGot: AnsiString;
  lErrors, lIdx: Integer;

// Reports aMsg and counts an error when aCond is false.
procedure Check(aCond: Boolean; const aMsg: string);

begin
  if not aCond then
    begin
    Writeln('FAIL: ', aMsg);
    Inc(lErrors);
    end;
end;


// True when every byte after the buffer still has the guard value.
function GuardIntact: Boolean;

var
  lPos: Integer;

begin
  Result := True;
  for lPos := Low(lB.Guard) to High(lB.Guard) do
    if lB.Guard[lPos] <> cGuard then
      Exit(False);
end;


begin
  lErrors := 0;
  SetLength(lExpected, cCount);
  for lIdx := 1 to cCount do
    lExpected[lIdx] := AnsiChar(Ord('a') + (lIdx mod 26));
  lL := luaL_newstate;
  try
    FillChar(lB.Guard, SizeOf(lB.Guard), cGuard);
    luaL_buffinit(lL, @lB.Buffer);
    for lIdx := 1 to cCount do
      luaL_addchar(@lB.Buffer, lExpected[lIdx]);
    luaL_pushresult(@lB.Buffer);
    lGot := lua_tostring(lL, -1);
    lua_pop(lL, 1);
    Check(lGot = lExpected, 'luaL_addchar appends the characters in order');
    Check(GuardIntact, 'luaL_addchar stays inside the buffer');

    FillChar(lB.Guard, SizeOf(lB.Guard), cGuard);
    luaL_buffinit(lL, @lB.Buffer);
    luaL_addlstring(@lB.Buffer, PAnsiChar(lExpected), Length(lExpected));
    luaL_pushresult(@lB.Buffer);
    lGot := lua_tostring(lL, -1);
    lua_pop(lL, 1);
    Check(lGot = lExpected, 'luaL_addlstring appends the string');
    Check(GuardIntact, 'luaL_addlstring of the C library stays inside the buffer');
  finally
    lua_close(lL);
  end;
  if lErrors = 0 then
    Writeln('OK')
  else
    Halt(1);
end.
