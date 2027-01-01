{ Tests of CPU on x86 processors: the instructions that the processor
  supports can be executed, the AVX and APX functions follow the state of
  the operating system, and the 128-bit compare and exchange. }
unit utcpu;

{$mode objfpc}{$H+}
{$ASMMODE ATT}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.PUnit, utrtl, System.CPU;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, punit, utrtl, cpu;
{$ENDIF FPC_DOTTEDUNITS}

procedure ExecuteCMOV; assembler; nostackframe;

asm
  cmove %eax,%eax
  fldz
  fldz
  fcmove %st(1),%st(0)
  fstpl %st(0)
  fstpl %st(0)
end;


procedure ExecuteSSE3; assembler; nostackframe;

asm
  pxor %xmm0,%xmm0
  haddpd %xmm0,%xmm0
end;


procedure ExecuteSSSE3; assembler; nostackframe;

asm
  pxor %xmm0,%xmm0
  phaddsw %xmm0,%xmm0
end;


procedure ExecuteAES; assembler; nostackframe;

asm
  pxor %xmm0,%xmm0
  aesenc %xmm0,%xmm0
end;


procedure ExecuteAVX; assembler; nostackframe;

asm
  vpxor %xmm0,%xmm0,%xmm0
end;


procedure ExecuteAVX2; assembler; nostackframe;

asm
  vpxor %ymm0,%ymm0,%ymm0
end;


procedure ExecuteAVX512F; assembler; nostackframe;

asm
  vpxor %ymm0,%ymm0,%ymm0
  vaddpd %zmm0,%zmm0,%zmm0
end;


procedure ExecuteAVX512VNNI; assembler; nostackframe;

asm
  vpxor %ymm0,%ymm0,%ymm0
  vpdpbusd %zmm0,%zmm0,%zmm0
end;


procedure ExecuteAVX512BITALG; assembler; nostackframe;

asm
  vpxor %ymm0,%ymm0,%ymm0
  vpopcntb %zmm0,%zmm0
end;


procedure ExecuteAVX512VBMI; assembler; nostackframe;

asm
  vpxor %ymm0,%ymm0,%ymm0
  vpermi2b %zmm0,%zmm0,%zmm0
end;


procedure ExecuteAVX512VBMI2; assembler; nostackframe;

asm
  vpxor %ymm0,%ymm0,%ymm0
  vpexpandw %zmm0,%zmm0
end;


procedure ExecuteVAES; assembler; nostackframe;

asm
  vpxor %ymm0,%ymm0,%ymm0
  vaesenc %ymm0,%ymm0,%ymm0
end;


procedure ExecuteFMA; assembler; nostackframe;

asm
  pxor %xmm0,%xmm0
  vfmadd132ss %xmm0,%xmm0,%xmm0
end;


procedure ExecuteSHA; assembler; nostackframe;

asm
  pxor %xmm0,%xmm0
  sha256rnds2 %xmm0,%xmm0
end;


procedure ExecuteLZCNT; assembler; nostackframe;

asm
  lzcnt %eax,%eax
end;


procedure ExecuteADX; assembler; nostackframe;

asm
  adcx %eax,%eax
end;


procedure ExecuteRDSEED; assembler; nostackframe;

asm
  rdseed %eax
end;


// Executes the instructions of a processor feature when the processor supports it
procedure CheckFeature(const aName: string; aSupported: Boolean; aExecute: TProcedure);

var
  lError: string;

begin
  if not aSupported then
    Exit;
  lError:='';
  try
    aExecute();
  except
    on E: Exception do
      lError:=string(E.ClassName)+': '+E.Message;
  end;
  AssertEquals(aName+' is supported, and its instructions can be executed','',lError);
end;


Function TestInstructions : TTestString;

begin
  Result:='';
  CheckFeature('CMOV',CMOVSupport,@ExecuteCMOV);
  CheckFeature('SSE3',SSE3Support,@ExecuteSSE3);
  CheckFeature('SSSE3',SSSE3Support,@ExecuteSSSE3);
  CheckFeature('AES',AESSupport,@ExecuteAES);
  CheckFeature('AVX',AVXSupport,@ExecuteAVX);
  CheckFeature('AVX2',AVX2Support,@ExecuteAVX2);
  CheckFeature('AVX512F',AVX512FSupport,@ExecuteAVX512F);
  CheckFeature('AVX512VNNI',AVX512VNNISupport,@ExecuteAVX512VNNI);
  CheckFeature('AVX512BITALG',AVX512BITALGSupport,@ExecuteAVX512BITALG);
  CheckFeature('AVX512VBMI',AVX512VBMISupport,@ExecuteAVX512VBMI);
  CheckFeature('AVX512VBMI2',AVX512VBMI2Support,@ExecuteAVX512VBMI2);
  CheckFeature('VAES',VAESSupport,@ExecuteVAES);
  CheckFeature('FMA',FMASupport,@ExecuteFMA);
  CheckFeature('SHA',SHASupport,@ExecuteSHA);
  CheckFeature('LZCNT',LZCNTSupport,@ExecuteLZCNT);
  CheckFeature('ADX',ADXSupport,@ExecuteADX);
  CheckFeature('RDSEED',RDSEEDSupport,@ExecuteRDSEED);
end;


const
  // Processor states in the XCR0 register
  AVXState = $6;
  AVX512State = $E6;
  APXState = $80000;

// Returns the low part of the XCR0 register
function ReadXCR0: DWord; assembler; nostackframe;

asm
  xorl %ecx,%ecx
  xgetbv
end;


// Returns whether the operating system enables all processor states of aMask
function StateEnabled(aMask: DWord): Boolean;

const
  OSXSAVE = 1 shl 27;

begin
  Result:=False;
{$IFDEF CPUI386}
  if not cpuid_support then
    Exit;
{$ENDIF}
  if (CPUID(1).ecx and OSXSAVE)<>0 then
    Result:=(ReadXCR0 and aMask)=aMask;
end;


Function TestAVXState : TTestString;

begin
  Result:='';
  if StateEnabled(AVXState) then
    Exit;
  AssertFalse('AVXSupport',AVXSupport);
  AssertFalse('AVX2Support',AVX2Support);
  AssertFalse('FMASupport',FMASupport);
  AssertFalse('F16CSupport',F16CSupport);
  AssertFalse('VAESSupport',VAESSupport);
  AssertFalse('VCLMULSupport',VCLMULSupport);
  AssertFalse('SHA512Support',SHA512Support);
  AssertFalse('SM3Support',SM3Support);
  AssertFalse('SM4Support',SM4Support);
end;


Function TestAPXState : TTestString;

begin
  Result:='';
  if not StateEnabled(APXState) then
    AssertFalse('APXSupport',APXSupport);
end;


Function TestAVX512State : TTestString;

begin
  Result:='';
{$IFNDEF DARWIN}
  if StateEnabled(AVX512State) then
    Exit;
  AssertFalse('AVX512FSupport',AVX512FSupport);
  AssertFalse('AVX512DQSupport',AVX512DQSupport);
  AssertFalse('AVX512IFMASupport',AVX512IFMASupport);
  AssertFalse('AVX512PFSupport',AVX512PFSupport);
  AssertFalse('AVX512ERSupport',AVX512ERSupport);
  AssertFalse('AVX512CDSupport',AVX512CDSupport);
  AssertFalse('AVX512BWSupport',AVX512BWSupport);
  AssertFalse('AVX512VLSupport',AVX512VLSupport);
  AssertFalse('AVX512VBMISupport',AVX512VBMISupport);
  AssertFalse('AVX512VBMI2Support',AVX512VBMI2Support);
  AssertFalse('AVX512VNNISupport',AVX512VNNISupport);
  AssertFalse('AVX512BITALGSupport',AVX512BITALGSupport);
  AssertFalse('AVX512VPOPCNTDQSupport',AVX512VPOPCNTDQSupport);
  AssertFalse('AVX512BF16Support',AVX512BF16Support);
  AssertFalse('AVX512FP16Support',AVX512FP16Support);
  AssertFalse('AVX512VP2INTERSECTSupport',AVX512VP2INTERSECTSupport);
  AssertFalse('AVX5124VNNIWSupport',AVX5124VNNIWSupport);
  AssertFalse('AVX5124FMAPSSupport',AVX5124FMAPSSupport);
  AssertFalse('AVX101Support',AVX101Support);
  AssertFalse('AVX102Support',AVX102Support);
  AssertFalse('AVX10_256Support',AVX10_256Support);
  AssertFalse('AVX10_512Support',AVX10_512Support);
{$ENDIF}
end;


Function TestCompareExchange128 : TTestString;

const
  OldLo = QWord($123456789ABCDEF0);
  OldHi = QWord($1ABCDEF012345678);
  NewLo = QWord($0FEDCBA987654321);
  NewHi = QWord($1122334455667788);

var
  lBuffer: array[0..31] of Byte;
  lTarget: ^Int128Rec;
  lOld, lNew, lOther, lResult: Int128Rec;

begin
  Result:='';
{$IFDEF CPUX86_64}
  AssertEquals('CMPXCHG16BSupport',InterlockedCompareExchange128Support,CMPXCHG16BSupport);
{$ENDIF}
  if not InterlockedCompareExchange128Support then
    begin
    Ignore('The processor has no 128-bit compare and exchange');
    Exit;
    end;
  lTarget:=Align(@lBuffer,16);
  lOld.Lo:=OldLo;
  lOld.Hi:=OldHi;
  lNew.Lo:=NewLo;
  lNew.Hi:=NewHi;
  lOther.Lo:=OldLo;
  lOther.Hi:=NewHi;
  lTarget^:=lOld;
  lResult:=InterlockedCompareExchange128(lTarget^,lNew,lOther);
  AssertTrue('A different value: returns the current value',(lResult.Lo=OldLo) and (lResult.Hi=OldHi));
  AssertTrue('A different value: the target is not changed',(lTarget^.Lo=OldLo) and (lTarget^.Hi=OldHi));
  lResult:=InterlockedCompareExchange128(lTarget^,lNew,lOld);
  AssertTrue('The same value: returns the old value',(lResult.Lo=OldLo) and (lResult.Hi=OldHi));
  AssertTrue('The same value: the target is changed',(lTarget^.Lo=NewLo) and (lTarget^.Hi=NewHi));
end;


procedure RegisterTests;

var
  lSuite: PSuite;

begin
  lSuite:=EnsureSuite('CPU');
  AddTest('Instructions',@TestInstructions,lSuite);
  AddTest('AVXState',@TestAVXState,lSuite);
  AddTest('APXState',@TestAPXState,lSuite);
  AddTest('AVX512State',@TestAVX512State,lSuite);
  AddTest('CompareExchange128',@TestCompareExchange128,lSuite);
end;


initialization
  RegisterTests;
end.
