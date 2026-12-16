{$mode objfpc}
uses sysutils;

{$r+}

var
  a1: array[-5..6] of byte;
  a2: array[-12..-1] of byte;
  a3: array[0..6] of byte;
  a4: array[1..12] of byte;

  c: cardinal;
  l: longint;
  b: byte;
  finalerror: boolean;

function check_longint(l: longint; res1, res2, res3, res4: boolean): boolean;
var
  caught,
  error: boolean;
begin
  result := false;

  caught := false;
  try
    b := a1[l];
  except
    caught := true;
  end;
  error := caught <> res1;
  if error then writeln('long 1 failed for ',l);
  result := result or error;

  caught := false;
  try
    b := a2[l];
  except
    caught := true;
  end;
  error := caught <> res2;
  if error then writeln('long 2 failed for ',l);
  result := result or error;

  caught := false;
  try
    b := a3[l];
  except
    caught := true;
  end;
  error := caught <> res3;
  if error then writeln('long 3 failed for ',l);
  result := result or error;

  caught := false;
  try
    b := a4[l];
  except
    caught := true;
  end;
  error := caught <> res4;
  if error then writeln('long 4 failed for ',l);
  result := result or error;
  writeln;
end;

function check_cardinal(l: cardinal; res1, res2, res3, res4: boolean): boolean;
var
  caught,
  error: boolean;
begin
  result := false;

  caught := false;
  try
    b := a1[l];
  except
    caught := true;
  end;
  error := caught <> res1;
  if error then writeln('card 1 failed for ',l);
  result := result or error;

  caught := false;
  try
    b := a2[l];
  except
    caught := true;
  end;
  error := caught <> res2;
  if error then writeln('card 2 failed for ',l);
  result := result or error;

  caught := false;
  try
    b := a3[l];
  except
    caught := true;
  end;
  error := caught <> res3;
  if error then writeln('card 3 failed for ',l);
  result := result or error;

  caught := false;
  try
    b := a4[l];
  except
    caught := true;
  end;
  error := caught <> res4;
  if error then writeln('card 4 failed for ',l);
  result := result or error;
  writeln;
end;


type
  tsub_signed = -5..5;
  tsub_unsigned = 1..10;

var
  side_effect_count: longint;
  side_effect_val: longint;
  ch_sink: ansichar;

function get_index_with_side_effect: longint;
begin
  inc(side_effect_count);
  result := side_effect_val;
end;

{$ifndef cpujvm}
procedure touch_char(var ch: ansichar);
begin
  ch_sink := ch;
end;
{$endif}

function check_openstr_types(var s: openstring; const name: shortstring): boolean;
var
  caught: boolean;
  hi: longint;

  procedure expect_read_longint(idx: longint; shouldfail: boolean);
  begin
    caught := false;
    try
      ch_sink := s[idx];
    except
      {$ifndef cpujvm}on ERangeError do{$endif}
        caught := true;
    end;
    if caught <> shouldfail then
      begin
        writeln(name, ' read longint failed for ', idx, ' (high=', hi, ')');
        result := true;
      end;
  end;

  procedure expect_write_longint(idx: longint; shouldfail: boolean);
  var
    saved: ansichar;
  begin
    saved := s[0];
    caught := false;
    try
      s[idx] := 'Z';
    except
      {$ifndef cpujvm}on ERangeError do{$endif}
        caught := true;
    end;
    s[0] := saved;
    if caught <> shouldfail then
      begin
        writeln(name, ' write longint failed for ', idx, ' (high=', hi, ')');
        result := true;
      end;
  end;

  procedure expect_read_shortint(idx: shortint; shouldfail: boolean);
  begin
    caught := false;
    try
      ch_sink := s[idx];
    except
      {$ifndef cpujvm}on ERangeError do{$endif}
        caught := true;
    end;
    if caught <> shouldfail then
      begin
        writeln(name, ' read shortint failed for ', idx, ' (high=', hi, ')');
        result := true;
      end;
  end;

  procedure expect_read_byte(idx: byte; shouldfail: boolean);
  begin
    caught := false;
    try
      ch_sink := s[idx];
    except
      {$ifndef cpujvm}on ERangeError do{$endif}
        caught := true;
    end;
    if caught <> shouldfail then
      begin
        writeln(name, ' read byte failed for ', idx, ' (high=', hi, ')');
        result := true;
      end;
  end;

  procedure expect_read_smallint(idx: smallint; shouldfail: boolean);
  begin
    caught := false;
    try
      ch_sink := s[idx];
    except
      {$ifndef cpujvm}on ERangeError do{$endif}
        caught := true;
    end;
    if caught <> shouldfail then
      begin
        writeln(name, ' read smallint failed for ', idx, ' (high=', hi, ')');
        result := true;
      end;
  end;

  procedure expect_read_word(idx: word; shouldfail: boolean);
  begin
    caught := false;
    try
      ch_sink := s[idx];
    except
      {$ifndef cpujvm}on ERangeError do{$endif}
        caught := true;
    end;
    if caught <> shouldfail then
      begin
        writeln(name, ' read word failed for ', idx, ' (high=', hi, ')');
        result := true;
      end;
  end;

  procedure expect_read_cardinal(idx: cardinal; shouldfail: boolean);
  begin
    caught := false;
    try
      ch_sink := s[idx];
    except
      {$ifndef cpujvm}on ERangeError do{$endif}
        caught := true;
    end;
    if caught <> shouldfail then
      begin
        writeln(name, ' read cardinal failed for ', idx, ' (high=', hi, ')');
        result := true;
      end;
  end;

  procedure expect_read_int64(idx: int64; shouldfail: boolean);
  begin
    caught := false;
    try
      ch_sink := s[idx];
    except
      {$ifndef cpujvm}on ERangeError do{$endif}
        caught := true;
    end;
    if caught <> shouldfail then
      begin
        writeln(name, ' read int64 failed for ', idx, ' (high=', hi, ')');
        result := true;
      end;
  end;

  procedure expect_read_qword(idx: qword; shouldfail: boolean);
  begin
    caught := false;
    try
      ch_sink := s[idx];
    except
      {$ifndef cpujvm}on ERangeError do{$endif}
        caught := true;
    end;
    if caught <> shouldfail then
      begin
        writeln(name, ' read qword failed for ', idx, ' (high=', hi, ')');
        result := true;
      end;
  end;

  procedure expect_read_sub_signed(idx: tsub_signed; shouldfail: boolean);
  begin
    caught := false;
    try
      ch_sink := s[idx];
    except
      {$ifndef cpujvm}on ERangeError do{$endif}
        caught := true;
    end;
    if caught <> shouldfail then
      begin
        writeln(name, ' read signed subrange failed for ', idx, ' (high=', hi, ')');
        result := true;
      end;
  end;

  procedure expect_read_sub_unsigned(idx: tsub_unsigned; shouldfail: boolean);
  begin
    caught := false;
    try
      ch_sink := s[idx];
    except
      {$ifndef cpujvm}on ERangeError do{$endif}
        caught := true;
    end;
    if caught <> shouldfail then
      begin
        writeln(name, ' read unsigned subrange failed for ', idx, ' (high=', hi, ')');
        result := true;
      end;
  end;

  procedure expect_nested(idx: longint; shouldfail: boolean);
  begin
    caught := false;
    try
      ch_sink := s[idx];
    except
      {$ifndef cpujvm}on ERangeError do{$endif}
        caught := true;
    end;
    if caught <> shouldfail then
      begin
        writeln(name, ' nested failed for ', idx, ' (high=', hi, ')');
        result := true;
      end;
  end;

  procedure expect_side_effect(idx: longint; shouldfail: boolean);
  begin
    side_effect_count := 0;
    side_effect_val := idx;
    caught := false;
    try
      ch_sink := s[get_index_with_side_effect];
    except
      {$ifndef cpujvm}on ERangeError do{$endif}
        caught := true;
    end;
    if (caught <> shouldfail) or (side_effect_count <> 1) then
      begin
        writeln(name, ' side effect failed for ', idx, ' (count=', side_effect_count, ')');
        result := true;
      end;
  end;

{$ifndef cpujvm}
  procedure expect_var_and_addr(idx: longint; shouldfail: boolean);
  var
    p: ^ansichar;
  begin
    caught := false;
    try
      touch_char(s[idx]);
    except
      on ERangeError do
        caught := true;
    end;
    if caught <> shouldfail then
      begin
        writeln(name, ' var elem failed for ', idx, ' (high=', hi, ')');
        result := true;
      end;

    caught := false;
    try
      p := @s[idx];
      ch_sink := p^;
    except
      on ERangeError do
        caught := true;
    end;
    if caught <> shouldfail then
      begin
        writeln(name, ' addr elem failed for ', idx, ' (high=', hi, ')');
        result := true;
      end;
  end;
{$endif}

begin
  result := false;
  hi := high(s);

  { constant indexes }
  caught := false;
  try
    ch_sink := s[0];
  except
    {$ifndef cpujvm}on ERangeError do{$endif}
      caught := true;
  end;
  if caught then
    begin
      writeln(name, ' const 0 failed (high=', hi, ')');
      result := true;
    end;

  caught := false;
  try
    ch_sink := s[1];
  except
    {$ifndef cpujvm}on ERangeError do{$endif}
      caught := true;
  end;
  if caught <> (1 > hi) then
    begin
      writeln(name, ' const 1 failed (high=', hi, ')');
      result := true;
    end;

  caught := false;
  try
    ch_sink := s[5];
  except
    {$ifndef cpujvm}on ERangeError do{$endif}
      caught := true;
  end;
  if caught <> (5 > hi) then
    begin
      writeln(name, ' const 5 failed (high=', hi, ')');
      result := true;
    end;

  caught := false;
  try
    ch_sink := s[255];
  except
    {$ifndef cpujvm}on ERangeError do{$endif}
      caught := true;
  end;
  if caught <> (255 > hi) then
    begin
      writeln(name, ' const 255 failed (high=', hi, ')');
      result := true;
    end;

  { longint read and write }
  expect_read_longint(low(longint), true);
  expect_read_longint(-1, true);
  expect_read_longint(0, false);
  expect_read_longint(hi, false);
  expect_read_longint(hi + 1, true);
  expect_read_longint(255, 255 > hi);
  expect_read_longint(256, true);
  expect_read_longint(high(longint), true);

  expect_write_longint(-1, true);
  expect_write_longint(0, false);
  expect_write_longint(hi, false);
  expect_write_longint(hi + 1, true);
  expect_write_longint(256, true);

  { shortint: -1 must fail even when high(s) = 255 }
  expect_read_shortint(-128, true);
  expect_read_shortint(-1, true);
  expect_read_shortint(0, false);
  expect_read_shortint(1, 1 > hi);
  expect_read_shortint(5, 5 > hi);
  expect_read_shortint(127, 127 > hi);

  { byte }
  expect_read_byte(0, false);
  expect_read_byte(byte(hi), false);
  if hi < 255 then
    expect_read_byte(byte(hi + 1), true);
  expect_read_byte(255, 255 > hi);

  { smallint and word }
  expect_read_smallint(-1, true);
  expect_read_smallint(smallint(hi), false);
  expect_read_smallint(smallint(hi + 1), true);
  expect_read_smallint(256, true);

  expect_read_word(0, false);
  expect_read_word(word(hi), false);
  expect_read_word(word(hi + 1), true);
  expect_read_word(256, true);
  expect_read_word(65535, true);

  { cardinal }
  expect_read_cardinal(0, false);
  expect_read_cardinal(cardinal(hi), false);
  expect_read_cardinal(cardinal(hi + 1), true);
  expect_read_cardinal(256, true);
  expect_read_cardinal(high(cardinal), true);

  { int64 and qword }
  expect_read_int64(low(int64), true);
  expect_read_int64(-1, true);
  expect_read_int64(0, false);
  expect_read_int64(hi, false);
  expect_read_int64(hi + 1, true);
  expect_read_int64(int64(1) shl 32, true);
  expect_read_int64(high(int64), true);

  expect_read_qword(0, false);
  expect_read_qword(qword(hi), false);
  expect_read_qword(qword(hi + 1), true);
  expect_read_qword(qword(1) shl 32, true);
  expect_read_qword(high(qword), true);

  { subranges }
  expect_read_sub_signed(-1, true);
  expect_read_sub_signed(0, false);
  expect_read_sub_signed(5, 5 > hi);
  expect_read_sub_unsigned(1, 1 > hi);
  expect_read_sub_unsigned(5, 5 > hi);
  expect_read_sub_unsigned(10, 10 > hi);

  { nested procedure }
  expect_nested(-1, true);
  expect_nested(hi, false);
  expect_nested(hi + 1, true);

  { side-effect index evaluated once }
  expect_side_effect(0, false);
  expect_side_effect(hi, false);
  expect_side_effect(hi + 1, true);
  expect_side_effect(-1, true);

{$ifndef cpujvm}
  { passing element as var parameter and taking address }
  expect_var_and_addr(-1, true);
  expect_var_and_addr(hi, false);
  expect_var_and_addr(hi + 1, true);
{$endif}
end;

function check_openstr_forward(var s: openstring; const name: shortstring): boolean;
begin
  result := check_openstr_types(s, name);
end;

{$P+}
function check_openstr_pswitch(var s: shortstring; idx: longint; shouldfail: boolean): boolean;
var
  caught: boolean;
begin
  caught := false;
  try
    ch_sink := s[idx];
  except
    {$ifndef cpujvm}on ERangeError do{$endif}
      caught := true;
  end;
  result := caught <> shouldfail;
  if result then
    writeln('pswitch openstr failed for ', idx, ' (high=', high(s), ')');
end;
{$P-}

function check_openstr_out(out s: openstring; idx: longint; shouldfail: boolean): boolean;
var
  caught: boolean;
begin
  s := '';
  caught := false;
  try
    s[idx] := 'A';
  except
    {$ifndef cpujvm}on ERangeError do{$endif}
      caught := true;
  end;
  result := caught <> shouldfail;
  if result then
    writeln('out openstr failed for ', idx, ' (high=', high(s), ')');
end;

function check_openstr_const(const s: openstring; idx: longint; shouldfail: boolean): boolean;
var
  caught: boolean;
begin
  caught := false;
  try
    ch_sink := s[idx];
  except
    {$ifndef cpujvm}on ERangeError do{$endif}
      caught := true;
  end;
  result := caught <> shouldfail;
  if result then
    writeln('const openstr failed for ', idx, ' (high=', high(s), ')');
end;

function check_openstr_const_lit(const s: openstring): boolean;
var
  caught: boolean;
begin
  result := false;
  caught := false;
  try
    ch_sink := s[0];
  except
    {$ifndef cpujvm}on ERangeError do{$endif}
      caught := true;
  end;
  if caught then
    begin
      writeln('const empty openstr [0] failed');
      result := true;
    end;

  caught := false;
  try
    ch_sink := s[1];
  except
    {$ifndef cpujvm}on ERangeError do{$endif}
      caught := true;
  end;
  if not caught then
    begin
      writeln('const empty openstr [1] should fail');
      result := true;
    end;
end;

procedure write_openstr_inline(var s: openstring; idx: longint); inline;
begin
  s[idx] := 'Q';
end;

function check_openstr_inline(var s: openstring): boolean;
var
  caught: boolean;
  hi: longint;
begin
  result := false;
  hi := high(s);

  caught := false;
  try
    write_openstr_inline(s, hi);
  except
    {$ifndef cpujvm}on ERangeError do{$endif}
      caught := true;
  end;
  if caught then
    begin
      writeln('inline openstr failed for high=', hi);
      result := true;
    end;

  caught := false;
  try
    write_openstr_inline(s, hi + 1);
  except
    {$ifndef cpujvm}on ERangeError do{$endif}
      caught := true;
  end;
  if not caught then
    begin
      writeln('inline openstr should fail for high+1=', hi + 1);
      result := true;
    end;

  caught := false;
  try
    write_openstr_inline(s, -1);
  except
    {$ifndef cpujvm}on ERangeError do{$endif}
      caught := true;
  end;
  if not caught then
    begin
      writeln('inline openstr should fail for -1');
      result := true;
    end;
end;

{$ifndef cpujvm}
procedure read_openstr_cdecl(var s: openstring; idx: longint); cdecl;
begin
  ch_sink := s[idx];
end;
{$endif}

function test_openstrings: boolean;
var
  s1: string[1];
  s4: string[4];
  s255: shortstring;
  caught: boolean;
begin
  result := false;
  s1 := 'a';
  s4 := 'abcd';
  s255 := 'hello';

  result := check_openstr_types(s1, 's1') or result;
  result := check_openstr_types(s4, 's4') or result;
  result := check_openstr_types(s255, 's255') or result;

  result := check_openstr_forward(s4, 'fwd_s4') or result;

  result := check_openstr_pswitch(s4, 0, false) or result;
  result := check_openstr_pswitch(s4, 4, false) or result;
  result := check_openstr_pswitch(s4, 5, true) or result;
  result := check_openstr_pswitch(s4, -1, true) or result;

  result := check_openstr_out(s4, 4, false) or result;
  result := check_openstr_out(s4, 5, true) or result;
  result := check_openstr_out(s4, -1, true) or result;

  result := check_openstr_const(s4, 4, false) or result;
  result := check_openstr_const(s4, 5, true) or result;
  result := check_openstr_const(s4, -1, true) or result;
  result := check_openstr_const_lit('') or result;
  result := check_openstr_const('a', 0, false) or result;
  result := check_openstr_const('a', 1, false) or result;
  result := check_openstr_const('a', 2, true) or result;
  result := check_openstr_const('abc', 0, false) or result;
  result := check_openstr_const('abc', 3, false) or result;
  result := check_openstr_const('abc', 4, true) or result;

  result := check_openstr_inline(s4) or result;
  result := check_openstr_inline(s255) or result;

  { direct call to inline openstring procedure with fixed-size shortstring }
  caught := false;
  try
    write_openstr_inline(s4, 4);
  except
    {$ifndef cpujvm}on ERangeError do{$endif}
      caught := true;
  end;
  if caught then
    begin
      writeln('direct inline openstr s4[4] failed');
      result := true;
    end;

  caught := false;
  try
    write_openstr_inline(s4, 5);
  except
    {$ifndef cpujvm}on ERangeError do{$endif}
      caught := true;
  end;
  if not caught then
    begin
      writeln('direct inline openstr s4[5] should fail');
      result := true;
    end;

{$ifndef cpujvm}
  caught := false;
  try
    read_openstr_cdecl(s4, -1);
  except
    on ERangeError do
      caught := true;
  end;
  if not caught then
    begin
      writeln('cdecl openstr -1 should fail');
      result := true;
    end;

  caught := false;
  try
    read_openstr_cdecl(s4, 256);
  except
    on ERangeError do
      caught := true;
  end;
  if not caught then
    begin
      writeln('cdecl openstr 256 should fail');
      result := true;
    end;
{$endif}
end;


begin
  finalerror :=
    check_longint(-1,false,false,true,true);
  finalerror :=
    check_longint(-6,true,false,true,true) or finalerror;
  finalerror :=
    check_longint(0,false,true,false,true) or finalerror;
  finalerror :=
    check_cardinal(0,false,true,false,true) or finalerror;
  finalerror :=
    check_cardinal(cardinal($ffffffff),true,true,true,true) or finalerror;
  finalerror :=
    check_cardinal(5,false,true,false,false) or finalerror;
  finalerror :=
    test_openstrings or finalerror;
  if finalerror then
    begin
      writeln('Still errors in range checking for array/openstring indexes');
      halt(1);
    end;
end.
