{ %target=android }
{ %cpu=aarch64,x86_64 }

{ A 64-bit Android device can have memory pages of 16 KB. Its loader accepts only
  files whose segments are aligned to them. Checks this program's own file }
program tandroidpage1;

{$mode objfpc}

uses
  SysUtils, Classes;

const
  PageSize = 16*1024;
  PT_LOAD = 1;
  PT_GNU_RELRO = $6474e552;

type
  TElfHeader = packed record
    Ident: array[0..15] of byte;
    ObjType, Machine: word;
    Version: longword;
    Entry, PhOff, ShOff: qword;
    Flags: longword;
    EhSize, PhEntSize, PhNum, ShEntSize, ShNum, ShStrNdx: word;
  end;

  TProgramHeader = packed record
    SegType, Flags: longword;
    Offset, VAddr, PAddr, FileSize, MemSize, Align: qword;
  end;

var
  lFile: TFileStream;
  lElf: TElfHeader;
  lHeader: TProgramHeader;
  lIdx, lLoads, lRelros, lWrong: longint;
begin
  lLoads:=0;
  lRelros:=0;
  lWrong:=0;
  lFile:=TFileStream.Create('/proc/self/exe', fmOpenRead or fmShareDenyNone);
  lFile.ReadBuffer(lElf, SizeOf(lElf));
  for lIdx:=0 to lElf.PhNum-1 do
    begin
      lFile.Position:=lElf.PhOff+qword(lIdx)*lElf.PhEntSize;
      lFile.ReadBuffer(lHeader, SizeOf(lHeader));
      case lHeader.SegType of
        PT_LOAD:
          begin
            inc(lLoads);
            if (lHeader.Align<PageSize) or
               (lHeader.VAddr mod PageSize<>lHeader.Offset mod PageSize) then
              begin
                writeln('segment at ', HexStr(lHeader.VAddr, 16), ': alignment ', lHeader.Align);
                inc(lWrong);
              end;
          end;
        PT_GNU_RELRO:
          begin
            { the loader makes whole pages read-only, up to the end of this area }
            inc(lRelros);
            if (lHeader.VAddr+lHeader.MemSize) mod PageSize<>0 then
              begin
                writeln('read-only area ends at ', HexStr(lHeader.VAddr+lHeader.MemSize, 16));
                inc(lWrong);
              end;
          end;
      end;
    end;
  lFile.Free;
  { the compiler asks the linker for this area }
  if (lLoads=0) or (lRelros<>1) then
    begin
      writeln('segments: ', lLoads, ', read-only areas: ', lRelros);
      halt(2);
    end;
  if lWrong<>0 then
    halt(1);
  writeln('ok');
end.
