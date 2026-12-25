{ %FAIL }
{ %CPU=aarch64 }
{ %TARGET=win64 }
{ %SCANMESSAGES=7112,7113 }

{ the registers and offsets the assembler reader takes in .seh_savefreg,
  .seh_savefreg_x, .seh_savefregp and .seh_savefregp_x: a line without a marker
  must be accepted, a line with one refused with that message (the markers sit
  in // comments: in an aarch64 assembler block a brace opens a register list).
  The unwind codes
  hold d8 - d15 for a single register and d8/d9 - d14/d15 for a pair, an offset
  in steps of eight up to 504, and a pre-indexed (_x) offset from -8 down to -256
  for a single register and to -512 for a pair }
program tsehfrega64w2;

procedure p; assembler; nostackframe;
asm
  .seh_savefreg d8, 0
  .seh_savefreg d15, 504
  .seh_savefreg_x d8, -8
  .seh_savefreg_x d15, -256
  .seh_savefregp d8, d9, 0
  .seh_savefregp d14, d15, 504
  .seh_savefregp_x d8, d9, -8
  .seh_savefregp_x d14, d15, -512
  .seh_savefreg d7, 0  // { @msg=7113 }
  .seh_savefreg d16, 0  // { @msg=7113 }
  .seh_savefreg_x d16, -16  // { @msg=7113 }
  .seh_savefreg s8, 0  // { @msg=7113 }
  .seh_savefreg q8, 0  // { @msg=7113 }
  .seh_savefreg x19, 0  // { @msg=7113 }
  .seh_savefregp d7, d8, 0  // { @msg=7113 }
  .seh_savefregp d15, d16, 0  // { @msg=7113 }
  .seh_savefregp_x d15, d16, -16  // { @msg=7113 }
  .seh_savefregp d8, d10, 0  // { @msg=7113 }
  .seh_savefreg d8, 512  // { @msg=7112 }
  .seh_savefreg d8, 4  // { @msg=7112 }
  .seh_savefreg_x d8, 0  // { @msg=7112 }
  .seh_savefreg_x d8, -264  // { @msg=7112 }
  .seh_savefregp_x d8, d9, 0  // { @msg=7112 }
  .seh_savefregp_x d8, d9, -520  // { @msg=7112 }
end;

begin
end.
