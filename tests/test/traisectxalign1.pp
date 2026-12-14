{ %TARGET=win64 }
{ %CPU=x86_64 }

{ A raise records its backtrace with RtlVirtualUnwind. The context passed to it must be 16-byte aligned: Windows 11
  before version 24H2 stores the XMM registers a routine saved into it with aligned instructions. }
program traisectxalign1;

{$mode objfpc}

uses
  windows, sysutils;

type
  TUnwind = function(aType: DWord; aBase, aPc: QWord; aEntry, aContext: Pointer; aData: PPointer;
    aFrame: PQWord; aPointers: Pointer): Pointer;

var
  gUnwind: TUnwind;
  gCalls: LongInt;

// Ends the program when the context is misaligned, otherwise calls RtlVirtualUnwind.
function CheckedUnwind(aType: DWord; aBase, aPc: QWord; aEntry, aContext: Pointer; aData: PPointer;
  aFrame: PQWord; aPointers: Pointer): Pointer;

begin
  Inc(gCalls);
  if PtrUInt(aContext) and 15<>0 then
    begin
      Writeln('the context of a raise is not 16-byte aligned');
      Halt(1);
    end;
  Result:=gUnwind(aType,aBase,aPc,aEntry,aContext,aData,aFrame,aPointers);
end;

// Replaces every import of RtlVirtualUnwind in this program by CheckedUnwind; returns their number.
function HookImports: LongInt;

var
  lBase: PByte;
  lHeaders: PImageNtHeaders64;
  lImport: PIMAGE_IMPORT_DESCRIPTOR;
  lSlot: PPointer;
  lOld: DWord;

begin
  Result:=0;
  Pointer(gUnwind):=GetProcAddress(GetModuleHandle('kernel32.dll'),'RtlVirtualUnwind');
  lBase:=PByte(GetModuleHandle(nil));
  lHeaders:=PImageNtHeaders64(lBase+PImageDosHeader(lBase)^.e_lfanew);
  lImport:=PIMAGE_IMPORT_DESCRIPTOR(lBase+lHeaders^.OptionalHeader.DataDirectory[IMAGE_DIRECTORY_ENTRY_IMPORT].VirtualAddress);
  while lImport^.Name<>0 do
    begin
      lSlot:=PPointer(lBase+lImport^.FirstThunk);
      while lSlot^<>nil do
        begin
          if (lSlot^=Pointer(gUnwind)) and VirtualProtect(lSlot,SizeOf(Pointer),PAGE_READWRITE,@lOld) then
            begin
              lSlot^:=@CheckedUnwind;
              Inc(Result);
            end;
          Inc(lSlot);
        end;
      Inc(lImport);
    end;
end;

var
  lCaught: Boolean;

begin
  if HookImports=0 then
    begin
      Writeln('the import of RtlVirtualUnwind was not found or could not be replaced');
      Halt(2);
    end;
  lCaught:=False;
  try
    raise Exception.Create('mine');
  except
    on E: Exception do
      lCaught:=E.Message='mine';
  end;
  if not lCaught then
    Halt(3);
  if gCalls=0 then
    begin
      Writeln('the raise did not call RtlVirtualUnwind');
      Halt(4);
    end;
  Writeln('ok');
end.
