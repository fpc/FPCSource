{ Tests of the declarations of Windows, and of the signal handlers of Signals. }
unit utwindows;

{$mode objfpc}{$H+}

interface

implementation

{$IF NOT DEFINED(WINCE) and (DEFINED(CPUI386) or DEFINED(CPUX86_64))}
  {$DEFINE HASSIGNALS}
{$ENDIF}

{$IFDEF FPC_DOTTEDUNITS}
uses
  WinApi.Windows, {$IFDEF HASSIGNALS}WinApi.Signals, {$ENDIF}System.SysUtils, System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  Windows, {$IFDEF HASSIGNALS}signals, {$ENDIF}SysUtils, punit, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

var
  ItemCount: Integer;

// Returns a hidden window
function CreateTestWindow: HWND;

begin
  Result:=CreateWindowExW(0,'STATIC',nil,WS_POPUP,0,0,10,10,0,0,HInstance,nil);
  AssertTrue('CreateWindowExW',Result<>0);
end;


Function TestInvalidateRect : TTestString;

var
  lWindow: HWND;
  lRect: TRect;

begin
  Result:='';
  lWindow:=CreateTestWindow;
  try
    AssertTrue('InvalidateRect with a nil pointer',InvalidateRect(lWindow,Pointer(0),True));
    lRect:=Default(TRect);
    AssertTrue('InvalidateRect with a rectangle',InvalidateRect(lWindow,lRect,True));
  finally
    DestroyWindow(lWindow);
  end;
end;


Function TestWindowStyle : TTestString;

var
  lWindow: HWND;
  lStyle: DWORD;

begin
  Result:='';
  lWindow:=CreateTestWindow;
  try
{$PUSH}{$R-}
    SetWindowLong(lWindow,GWL_STYLE,WS_POPUP or WS_CLIPCHILDREN);
    lStyle:=DWORD(GetWindowLong(lWindow,GWL_STYLE));
{$POP}
    AssertTrue('WS_POPUP is set',(lStyle and WS_POPUP)<>0);
    AssertTrue('WS_CLIPCHILDREN is set',(lStyle and WS_CLIPCHILDREN)<>0);
  finally
    DestroyWindow(lWindow);
  end;
end;


Function TestSendInput : TTestString;

var
  lInput: TInput;

begin
  Result:='';
  AssertEquals('MOUSEEVENTF_WHEEL',$800,MOUSEEVENTF_WHEEL);
  AssertEquals('MOUSEEVENTF_XDOWN',$80,MOUSEEVENTF_XDOWN);
  AssertEquals('MOUSEEVENTF_XUP',$100,MOUSEEVENTF_XUP);
  AssertEquals('MOUSEEVENTF_VIRTUALDESK',$4000,MOUSEEVENTF_VIRTUALDESK);
  AssertEquals('WHEEL_DELTA',120,WHEEL_DELTA);
{$IFDEF WINCE}
  AssertEquals('MOUSEEVENTF_TOUCH',$100000,MOUSEEVENTF_TOUCH);
  AssertEquals('MOUSEEVENTF_ALLOWROTATION',$200000,MOUSEEVENTF_ALLOWROTATION);
{$ENDIF}
  AssertEquals('Size of TInput',{$IFDEF CPU64}40{$ELSE}28{$ENDIF},SizeOf(TInput));
  lInput:=Default(TInput);
  lInput._Type:=INPUT_MOUSE;
  lInput.mi.dx:=MulDiv(10,65535,639);
  lInput.mi.dy:=MulDiv(10,65535,479);
  lInput.mi.mouseData:=DWORD(-WHEEL_DELTA);
  lInput.mi.dwFlags:=MOUSEEVENTF_MOVE or MOUSEEVENTF_ABSOLUTE or MOUSEEVENTF_WHEEL;
  AssertEquals('Send no mouse events',0,SendInput(0,@lInput,SizeOf(lInput)));
  lInput:=Default(TInput);
  lInput._Type:=INPUT_KEYBOARD;
  lInput.ki.wVk:=VK_SHIFT;
  lInput.ki.dwFlags:=KEYEVENTF_KEYUP;
  AssertEquals('Send no key events',0,SendInput(0,@lInput,SizeOf(lInput)));
end;


Function TestStdHandles : TTestString;

begin
  Result:='';
  AssertEquals('STD_INPUT_HANDLE',Int64($FFFFFFF6),Int64(STD_INPUT_HANDLE));
  AssertEquals('STD_OUTPUT_HANDLE',Int64($FFFFFFF5),Int64(STD_OUTPUT_HANDLE));
  AssertEquals('STD_ERROR_HANDLE',Int64($FFFFFFF4),Int64(STD_ERROR_HANDLE));
end;


{$IFNDEF WINCE}
// Counts a window and stops
function CountWindow(aWindow: HWND; aParam: LPARAM): WINBOOL; stdcall;

begin
  Inc(ItemCount);
  Result:=False;
end;


Function TestEnumTaskWindows : TTestString;

var
  lWindow: HWND;

begin
  Result:='';
  lWindow:=CreateTestWindow;
  try
    ItemCount:=0;
    EnumTaskWindows(GetCurrentThreadId,@CountWindow,LPARAM(nil));
    AssertEquals('The enumeration stops after the first window',1,ItemCount);
  finally
    DestroyWindow(lWindow);
  end;
end;


Function TestCreateFont : TTestString;

var
  lFont: HFONT;
  lInfo: LOGFONTW;

begin
  Result:='';
  lFont:=CreateFont(16,0,0,0,FW_BOLD,0,0,0,ANSI_CHARSET,OUT_TT_PRECIS,
                    CLIP_DEFAULT_PRECIS,PROOF_QUALITY,FF_DONTCARE or DEFAULT_PITCH,'Verdana');
  AssertTrue('CreateFont',lFont<>0);
  lInfo:=Default(LOGFONTW);
  AssertTrue('GetObjectW',GetObjectW(lFont,SizeOf(lInfo),@lInfo)<>0);
  DeleteObject(lFont);
  AssertEquals('Height',16,lInfo.lfHeight);
  AssertEquals('Weight',FW_BOLD,lInfo.lfWeight);
  AssertEquals('Name','Verdana',string(UnicodeString(PWideChar(@lInfo.lfFaceName))));
end;


function GetLargestConsoleWindowSizeValue(aHandle: THandle): DWORD; stdcall;
  external 'kernel32' name 'GetLargestConsoleWindowSize';

Function TestLargestConsoleWindowSize : TTestString;

var
  lSize: COORD;
  lValue: DWORD;

begin
  Result:='';
  lSize:=GetLargestConsoleWindowSize(GetStdHandle(STD_OUTPUT_HANDLE));
  lValue:=GetLargestConsoleWindowSizeValue(GetStdHandle(STD_OUTPUT_HANDLE));
  AssertEquals('X',lValue and $FFFF,Word(lSize.X));
  AssertEquals('Y',lValue shr 16,Word(lSize.Y));
end;


Function TestInterlockedCompareExchange : TTestString;

var
  lTarget: PLongInt;

begin
  Result:='';
  New(lTarget);
  lTarget^:=0;
  AssertEquals('Result with the same value',0,
    {$IFDEF FPC_DOTTEDUNITS}WinApi.{$ENDIF}Windows.InterlockedCompareExchange(lTarget^,1,0));
  AssertEquals('Target with the same value',1,lTarget^);
  AssertEquals('Result with a different value',1,
    {$IFDEF FPC_DOTTEDUNITS}WinApi.{$ENDIF}Windows.InterlockedCompareExchange(lTarget^,2,0));
  AssertEquals('Target with a different value',1,lTarget^);
  Dispose(lTarget);
end;


// Counts an enumerated item and continues
function CountA(aStr: LPSTR): Boolean32; stdcall;

begin
  Inc(ItemCount);
  Result:=True;
end;


// Counts an enumerated item and continues
function CountW(aStr: LPWSTR): Boolean32; stdcall;

begin
  Inc(ItemCount);
  Result:=True;
end;


// Checks that at least aMinimum items were counted, and sets the count to 0
procedure CheckCount(const aName: string; aMinimum: Integer);

begin
  AssertTrue(aName+' enumerates at least '+IntToStr(aMinimum)+' items, count: '+IntToStr(ItemCount),ItemCount>=aMinimum);
  ItemCount:=0;
end;


Function TestEnumLocaleCallbacks : TTestString;

var
  lCodePageA: CODEPAGE_ENUMPROCA;
  lCodePageW: CODEPAGE_ENUMPROCW;
  lLocaleA: LOCALE_ENUMPROCA;
  lLocaleW: LOCALE_ENUMPROCW;
  lTimeA: TIMEFMT_ENUMPROCA;
  lTimeW: TIMEFMT_ENUMPROCW;
  lDateA: DATEFMT_ENUMPROCA;
  lDateW: DATEFMT_ENUMPROCW;
  lFlag: Boolean32;

begin
  Result:='';
  lFlag:=True;
  AssertEquals('Boolean32 True',1,LongInt(lFlag));
  lCodePageA:=@CountA;
  lCodePageW:=@CountW;
  lLocaleA:=@CountA;
  lLocaleW:=@CountW;
  lTimeA:=@CountA;
  lTimeW:=@CountW;
  lDateA:=@CountA;
  lDateW:=@CountW;
  ItemCount:=0;
  EnumSystemCodePagesA(lCodePageA,CP_INSTALLED);
  CheckCount('EnumSystemCodePagesA',2);
  EnumSystemCodePagesW(lCodePageW,CP_INSTALLED);
  CheckCount('EnumSystemCodePagesW',2);
  EnumSystemLocalesA(lLocaleA,LCID_SUPPORTED);
  CheckCount('EnumSystemLocalesA',2);
  EnumSystemLocalesW(lLocaleW,LCID_SUPPORTED);
  CheckCount('EnumSystemLocalesW',2);
  EnumTimeFormatsA(lTimeA,LOCALE_USER_DEFAULT,0);
  CheckCount('EnumTimeFormatsA',1);
  EnumTimeFormatsW(lTimeW,LOCALE_USER_DEFAULT,0);
  CheckCount('EnumTimeFormatsW',1);
  EnumDateFormatsA(lDateA,LOCALE_USER_DEFAULT,DATE_SHORTDATE);
  CheckCount('EnumDateFormatsA',1);
  EnumDateFormatsW(lDateW,LOCALE_USER_DEFAULT,DATE_SHORTDATE);
  CheckCount('EnumDateFormatsW',1);
end;


// Counts a resource type and continues
function CountTypeA(aModule: HMODULE; aType: LPSTR; aParam: LONG_PTR): WINBOOL; stdcall;

begin
  Inc(ItemCount);
  Result:=True;
end;


// Counts a resource type and continues
function CountTypeW(aModule: HMODULE; aType: LPWSTR; aParam: LONG_PTR): WINBOOL; stdcall;

begin
  Inc(ItemCount);
  Result:=True;
end;


// Checks the result and the number of resource types, and sets the count to 0
procedure CheckTypes(const aName: string; aResult: Boolean; aExpected: Integer);

begin
  AssertTrue(aName+', error '+IntToStr(GetLastError),aResult);
  AssertEquals(aName+': number of types',aExpected,ItemCount);
  ItemCount:=0;
end;


Function TestEnumResourceTypesEx : TTestString;

var
  lModule: HMODULE;
  lExpected: Integer;

begin
  Result:='';
  lModule:=LoadLibrary('user32.dll');
  AssertTrue('LoadLibrary',lModule<>0);
  try
    ItemCount:=0;
    AssertTrue('EnumResourceTypesA',EnumResourceTypesA(lModule,@CountTypeA,0));
    lExpected:=ItemCount;
    AssertTrue('EnumResourceTypesA finds types',lExpected>0);
    ItemCount:=0;
    CheckTypes('EnumResourceTypesExA',
      EnumResourceTypesExA(lModule,@CountTypeA,0,RESOURCE_ENUM_LN or RESOURCE_ENUM_MUI,0),lExpected);
    CheckTypes('EnumResourceTypesExW',
      EnumResourceTypesExW(lModule,@CountTypeW,0,RESOURCE_ENUM_LN or RESOURCE_ENUM_MUI or RESOURCE_ENUM_VALIDATE,0),lExpected);
    CheckTypes('EnumResourceTypesEx',
      EnumResourceTypesEx(lModule,ENUMRESTYPEPROC(@CountTypeA),0,RESOURCE_ENUM_LN or RESOURCE_ENUM_MUI,0),lExpected);
    AssertTrue('Language neutral types',EnumResourceTypesExA(lModule,@CountTypeA,0,RESOURCE_ENUM_LN,0));
    AssertTrue('Number of language neutral types',(ItemCount>0) and (ItemCount<=lExpected));
  finally
    FreeLibrary(lModule);
  end;
end;


// Checks the offset of a field
procedure CheckOffset(const aName: string; aExpected: Integer; aField: Pointer);

begin
  AssertEquals('Offset of '+aName,aExpected,Int64(PtrUInt(aField)));
end;


Function TestRawInputLayout : TTestString;

const
  PtrSize = SizeOf(Pointer);
  HeaderSize = 8+2*PtrSize;

begin
  Result:='';
  AssertEquals('Size of RAWINPUTHEADER',HeaderSize,SizeOf(RAWINPUTHEADER));
  CheckOffset('RAWINPUTHEADER.dwType',0,@PRAWINPUTHEADER(nil)^.dwType);
  CheckOffset('RAWINPUTHEADER.dwSize',4,@PRAWINPUTHEADER(nil)^.dwSize);
  CheckOffset('RAWINPUTHEADER.hDevice',8,@PRAWINPUTHEADER(nil)^.hDevice);
  CheckOffset('RAWINPUTHEADER.wParam',8+PtrSize,@PRAWINPUTHEADER(nil)^.wParam);
  AssertEquals('Size of RAWMOUSE',24,SizeOf(RAWMOUSE));
  CheckOffset('RAWMOUSE.usFlags',0,@PRAWMOUSE(nil)^.usFlags);
  CheckOffset('RAWMOUSE.ulButtons',4,@PRAWMOUSE(nil)^.ulButtons);
  CheckOffset('RAWMOUSE.usButtonFlags',4,@PRAWMOUSE(nil)^.usButtonFlags);
  CheckOffset('RAWMOUSE.usButtonData',6,@PRAWMOUSE(nil)^.usButtonData);
  CheckOffset('RAWMOUSE.ulRawButtons',8,@PRAWMOUSE(nil)^.ulRawButtons);
  CheckOffset('RAWMOUSE.lLastX',12,@PRAWMOUSE(nil)^.lLastX);
  CheckOffset('RAWMOUSE.lLastY',16,@PRAWMOUSE(nil)^.lLastY);
  CheckOffset('RAWMOUSE.ulExtraInformation',20,@PRAWMOUSE(nil)^.ulExtraInformation);
  AssertEquals('Size of RAWKEYBOARD',16,SizeOf(RAWKEYBOARD));
  CheckOffset('RAWKEYBOARD.MakeCode',0,@PRAWKEYBOARD(nil)^.MakeCode);
  CheckOffset('RAWKEYBOARD.Flags',2,@PRAWKEYBOARD(nil)^.Flags);
  CheckOffset('RAWKEYBOARD.Reserved',4,@PRAWKEYBOARD(nil)^.Reserved);
  CheckOffset('RAWKEYBOARD.VKey',6,@PRAWKEYBOARD(nil)^.VKey);
  CheckOffset('RAWKEYBOARD.Message',8,@PRAWKEYBOARD(nil)^.Message);
  CheckOffset('RAWKEYBOARD.ExtraInformation',12,@PRAWKEYBOARD(nil)^.ExtraInformation);
  AssertEquals('Size of RAWHID',12,SizeOf(RAWHID));
  CheckOffset('RAWHID.dwSizeHid',0,@PRAWHID(nil)^.dwSizeHid);
  CheckOffset('RAWHID.dwCount',4,@PRAWHID(nil)^.dwCount);
  CheckOffset('RAWHID.bRawData',8,@PRAWHID(nil)^.bRawData);
  AssertEquals('Size of RAWINPUT',HeaderSize+24,SizeOf(RAWINPUT));
  CheckOffset('RAWINPUT.header',0,@PRAWINPUT(nil)^.header);
  CheckOffset('RAWINPUT.data',HeaderSize,@PRAWINPUT(nil)^.data);
  CheckOffset('RAWINPUT.data.mouse',HeaderSize,@PRAWINPUT(nil)^.data.mouse);
  CheckOffset('RAWINPUT.data.keyboard',HeaderSize,@PRAWINPUT(nil)^.data.keyboard);
  CheckOffset('RAWINPUT.data.hid',HeaderSize,@PRAWINPUT(nil)^.data.hid);
  AssertEquals('Size of RAWINPUTDEVICE',8+PtrSize,SizeOf(RAWINPUTDEVICE));
  CheckOffset('RAWINPUTDEVICE.usUsagePage',0,@PRAWINPUTDEVICE(nil)^.usUsagePage);
  CheckOffset('RAWINPUTDEVICE.usUsage',2,@PRAWINPUTDEVICE(nil)^.usUsage);
  CheckOffset('RAWINPUTDEVICE.dwFlags',4,@PRAWINPUTDEVICE(nil)^.dwFlags);
  CheckOffset('RAWINPUTDEVICE.hwndTarget',8,@PRAWINPUTDEVICE(nil)^.hwndTarget);
  AssertEquals('Size of RAWINPUTDEVICELIST',2*PtrSize,SizeOf(RAWINPUTDEVICELIST));
  CheckOffset('RAWINPUTDEVICELIST.hDevice',0,@PRAWINPUTDEVICELIST(nil)^.hDevice);
  CheckOffset('RAWINPUTDEVICELIST.dwType',PtrSize,@PRAWINPUTDEVICELIST(nil)^.dwType);
end;


Function TestRawInputDeviceInfoLayout : TTestString;

begin
  Result:='';
  AssertEquals('Size of RID_DEVICE_INFO_MOUSE',16,SizeOf(RID_DEVICE_INFO_MOUSE));
  CheckOffset('RID_DEVICE_INFO_MOUSE.dwId',0,@PRID_DEVICE_INFO_MOUSE(nil)^.dwId);
  CheckOffset('RID_DEVICE_INFO_MOUSE.dwNumberOfButtons',4,@PRID_DEVICE_INFO_MOUSE(nil)^.dwNumberOfButtons);
  CheckOffset('RID_DEVICE_INFO_MOUSE.dwSampleRate',8,@PRID_DEVICE_INFO_MOUSE(nil)^.dwSampleRate);
  CheckOffset('RID_DEVICE_INFO_MOUSE.fHasHorizontalWheel',12,@PRID_DEVICE_INFO_MOUSE(nil)^.fHasHorizontalWheel);
  AssertEquals('Size of RID_DEVICE_INFO_KEYBOARD',24,SizeOf(RID_DEVICE_INFO_KEYBOARD));
  CheckOffset('RID_DEVICE_INFO_KEYBOARD.dwType',0,@PRID_DEVICE_INFO_KEYBOARD(nil)^.dwType);
  CheckOffset('RID_DEVICE_INFO_KEYBOARD.dwSubType',4,@PRID_DEVICE_INFO_KEYBOARD(nil)^.dwSubType);
  CheckOffset('RID_DEVICE_INFO_KEYBOARD.dwKeyboardMode',8,@PRID_DEVICE_INFO_KEYBOARD(nil)^.dwKeyboardMode);
  CheckOffset('RID_DEVICE_INFO_KEYBOARD.dwNumberOfFunctionKeys',12,@PRID_DEVICE_INFO_KEYBOARD(nil)^.dwNumberOfFunctionKeys);
  CheckOffset('RID_DEVICE_INFO_KEYBOARD.dwNumberOfIndicators',16,@PRID_DEVICE_INFO_KEYBOARD(nil)^.dwNumberOfIndicators);
  CheckOffset('RID_DEVICE_INFO_KEYBOARD.dwNumberOfKeysTotal',20,@PRID_DEVICE_INFO_KEYBOARD(nil)^.dwNumberOfKeysTotal);
  AssertEquals('Size of RID_DEVICE_INFO_HID',16,SizeOf(RID_DEVICE_INFO_HID));
  CheckOffset('RID_DEVICE_INFO_HID.dwVendorId',0,@PRID_DEVICE_INFO_HID(nil)^.dwVendorId);
  CheckOffset('RID_DEVICE_INFO_HID.dwProductId',4,@PRID_DEVICE_INFO_HID(nil)^.dwProductId);
  CheckOffset('RID_DEVICE_INFO_HID.dwVersionNumber',8,@PRID_DEVICE_INFO_HID(nil)^.dwVersionNumber);
  CheckOffset('RID_DEVICE_INFO_HID.usUsagePage',12,@PRID_DEVICE_INFO_HID(nil)^.usUsagePage);
  CheckOffset('RID_DEVICE_INFO_HID.usUsage',14,@PRID_DEVICE_INFO_HID(nil)^.usUsage);
  AssertEquals('Size of RID_DEVICE_INFO',32,SizeOf(RID_DEVICE_INFO));
  CheckOffset('RID_DEVICE_INFO.cbSize',0,@PRID_DEVICE_INFO(nil)^.cbSize);
  CheckOffset('RID_DEVICE_INFO.dwType',4,@PRID_DEVICE_INFO(nil)^.dwType);
  CheckOffset('RID_DEVICE_INFO.mouse',8,@PRID_DEVICE_INFO(nil)^.mouse);
  CheckOffset('RID_DEVICE_INFO.keyboard',8,@PRID_DEVICE_INFO(nil)^.keyboard);
  CheckOffset('RID_DEVICE_INFO.hid',8,@PRID_DEVICE_INFO(nil)^.hid);
end;


var
  SpinFlag: LongInt;

// Sets SpinFlag after a short delay
function SetSpinFlag(aParam: Pointer): DWORD; stdcall;

begin
  {$IFDEF FPC_DOTTEDUNITS}WinApi.{$ENDIF}Windows.Sleep(50);
  InterlockedExchange(SpinFlag,1);
  Result:=0;
end;


Function TestYieldProcessor : TTestString;

const
  SpinTimeout = 10000;

var
  lThread: THandle;
  lId, lStart: DWORD;
  lSpins: LongInt;
  lTimeout: Boolean;

begin
  Result:='';
  SpinFlag:=0;
  lSpins:=0;
  lTimeout:=False;
  SwitchToThread;
  lThread:=CreateThread(nil,0,@SetSpinFlag,nil,0,lId);
  AssertTrue('CreateThread',lThread<>0);
  lStart:=GetTickCount;
  while (InterlockedCompareExchange(SpinFlag,0,0)=0) and not lTimeout do
    begin
    YieldProcessor;
    Inc(lSpins);
    if (lSpins and $FFF)=0 then
      SwitchToThread;
    lTimeout:=GetTickCount-lStart>SpinTimeout;
    end;
  WaitForSingleObject(lThread,INFINITE);
  CloseHandle(lThread);
  AssertFalse('The flag of the thread is seen in time',lTimeout);
  AssertTrue('The loop waits for the thread',lSpins>0);
end;
{$ENDIF WINCE}


{$IFDEF HASSIGNALS}
const
  ThreadCount = 4;
  FaultsPerThread = 200;

var
  JumpBuffer: jmp_buf;
  CaughtSignal: LongInt;
  IntZero: LongInt = 0;
  FloatZero: Double = 0;
  FloatOne: Double = 1;
  FaultPage: PLongInt;
  ResumeCount: LongInt;
  ThreadFaults: array[1..ThreadCount] of LongInt;

threadvar
  ThreadJumpBuffer: jmp_buf;


Function TearDownSignals : TTestString;

begin
  Result:='';
  signal(SIGSEGV,@SIG_DFL);
  signal(SIGFPE,@SIG_DFL);
end;


// Writes to address nil
procedure DoAccessViolation;

begin
  PLongInt(nil)^:=1;
end;


// Divides an integer by zero
procedure DoIntDivZero;

var
  lValue: LongInt;

begin
  lValue:=1000 div IntZero;
  CaughtSignal:=lValue;
end;


// Divides a double by zero
procedure DoFloatDivZero;

var
  lValue: Double;

begin
  lValue:=FloatOne/FloatZero;
  FloatOne:=lValue;
end;


// Stores the signal and jumps back to JumpBuffer
function OnSignal(aSignal: LongInt): LongInt; cdecl;

begin
  CaughtSignal:=aSignal;
  LongJmp(JumpBuffer,1);
  Result:=0;
end;


// Makes FaultPage writable
function OnResume(aSignal: LongInt): LongInt; cdecl;

var
  lOld: DWORD;

begin
  Inc(ResumeCount);
  VirtualProtect(FaultPage,4096,PAGE_READWRITE,lOld);
  Result:=1;
end;


// Jumps back to the buffer of the current thread
function OnThreadSignal(aSignal: LongInt): LongInt; cdecl;

begin
  LongJmp(ThreadJumpBuffer,1);
  Result:=0;
end;


// Causes FaultsPerThread access violations, counted in ThreadFaults[aIndex]
function FaultThread(aIndex: Pointer): PtrInt;

var
  lCount: LongInt;

begin
  lCount:=0;
  while lCount<FaultsPerThread do
    if SetJmp(ThreadJumpBuffer)=0 then
      DoAccessViolation
    else
      Inc(lCount);
  ThreadFaults[PtrInt(aIndex)]:=lCount;
  Result:=0;
end;


// Returns whether an access violation raises EAccessViolation
function AccessViolationRaises: Boolean;

begin
  Result:=False;
  try
    DoAccessViolation;
  except
    on E: EAccessViolation do
      Result:=True;
  end;
end;


Function TestSignalDivByZero : TTestString;

begin
  Result:='';
  signal(SIGFPE,@OnSignal);
  AssertTrue('An access violation raises EAccessViolation when only SIGFPE has a handler',AccessViolationRaises);
  CaughtSignal:=0;
  if SetJmp(JumpBuffer)=0 then
    DoIntDivZero;
  AssertEquals('An integer division by zero calls the SIGFPE handler',SIGFPE,CaughtSignal);
  CaughtSignal:=0;
  if SetJmp(JumpBuffer)=0 then
    DoFloatDivZero;
  AssertEquals('A float division by zero calls the SIGFPE handler',SIGFPE,CaughtSignal);
  AssertTrue('Float operations work after the SIGFPE handler',FloatOne*3=3);
end;


Function TestSignalAccessViolation : TTestString;

var
  lExceptCalled: Boolean;

begin
  Result:='';
  AssertTrue('An access violation raises EAccessViolation without handlers',AccessViolationRaises);
  signal(SIGSEGV,@OnSignal);
  CaughtSignal:=0;
  lExceptCalled:=False;
  if SetJmp(JumpBuffer)=0 then
    try
      DoAccessViolation;
    except
      lExceptCalled:=True;
    end;
  AssertEquals('An access violation calls the SIGSEGV handler',SIGSEGV,CaughtSignal);
  AssertFalse('The SIGSEGV handler is called before the except block',lExceptCalled);
  signal(SIGSEGV,@SIG_DFL);
  AssertTrue('An access violation raises EAccessViolation with SIG_DFL',AccessViolationRaises);
end;


Function TestSignalResume : TTestString;

var
  lOld: DWORD;
  lBefore, lAfter: LongInt;

begin
  Result:='';
  FaultPage:=VirtualAlloc(nil,4096,MEM_COMMIT or MEM_RESERVE,PAGE_READWRITE);
  VirtualProtect(FaultPage,4096,PAGE_NOACCESS,lOld);
  signal(SIGSEGV,@OnResume);
  ResumeCount:=0;
  lBefore:=12345;
  FaultPage^:=lBefore+1;
  lAfter:=FaultPage^;
  VirtualFree(FaultPage,0,MEM_RELEASE);
  AssertEquals('The SIGSEGV handler is called once',1,ResumeCount);
  AssertEquals('The write is repeated after the handler',12346,lAfter);
  AssertEquals('The registers are unchanged',12345,lBefore);
end;


Function TestSignalThreads : TTestString;

var
  lThreads: array[1..ThreadCount] of TThreadID;
  I: Integer;

begin
  Result:='';
  signal(SIGSEGV,@OnThreadSignal);
  for I:=1 to ThreadCount do
    lThreads[I]:=BeginThread(@FaultThread,Pointer(PtrInt(I)));
  for I:=1 to ThreadCount do
    begin
    WaitForThreadTerminate(lThreads[I],0);
    CloseThread(lThreads[I]);
    end;
  for I:=1 to ThreadCount do
    AssertEquals('Access violations handled in thread '+IntToStr(I),FaultsPerThread,ThreadFaults[I]);
  TearDownSignals;
  AssertTrue('An access violation raises EAccessViolation after the threads',AccessViolationRaises);
end;
{$ENDIF HASSIGNALS}


procedure RegisterTests;

var
  lSuite: PSuite;

begin
  lSuite:=EnsureSuite('Windows');
  AddTest('InvalidateRect',@TestInvalidateRect,lSuite);
  AddTest('WindowStyle',@TestWindowStyle,lSuite);
  AddTest('SendInput',@TestSendInput,lSuite);
  AddTest('StdHandles',@TestStdHandles,lSuite);
{$IFNDEF WINCE}
  AddTest('EnumTaskWindows',@TestEnumTaskWindows,lSuite);
  AddTest('CreateFont',@TestCreateFont,lSuite);
  AddTest('LargestConsoleWindowSize',@TestLargestConsoleWindowSize,lSuite);
  AddTest('InterlockedCompareExchange',@TestInterlockedCompareExchange,lSuite);
  AddTest('EnumLocaleCallbacks',@TestEnumLocaleCallbacks,lSuite);
  AddTest('EnumResourceTypesEx',@TestEnumResourceTypesEx,lSuite);
  AddTest('RawInputLayout',@TestRawInputLayout,lSuite);
  AddTest('RawInputDeviceInfoLayout',@TestRawInputDeviceInfoLayout,lSuite);
  AddTest('YieldProcessor',@TestYieldProcessor,lSuite);
{$ENDIF WINCE}
{$IFDEF HASSIGNALS}
  lSuite:=AddSuite('Signals',nil,@TearDownSignals,nil,True);
  AddTest('DivByZero',@TestSignalDivByZero,lSuite);
  AddTest('AccessViolation',@TestSignalAccessViolation,lSuite);
  AddTest('Resume',@TestSignalResume,lSuite);
  AddTest('Threads',@TestSignalThreads,lSuite);
{$ENDIF HASSIGNALS}
end;


initialization
  RegisterTests;
end.
