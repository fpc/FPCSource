{ %cpu=i386 }
{ %target=linux,win32 }
{ %opt=-gw }

program tdwarfcallconv1;

{$mode objfpc}{$H+}

uses
  udwarfhelper, udwarfdump, SysUtils;

const
  PROG_NAME = 'tdwarfcallconv1.pp';
  DW_CC_nocall = $03;
  DW_CC_GNU_borland_fastcall_i386 = $41;
  DW_CC_BORLAND_stdcall = $b1;

var
  Failures: longint = 0;

procedure CcRegister(a, b: longint); register;
begin
end;

procedure CcStdcall(a, b: longint); stdcall;
begin
end;

procedure CcWinapi(a, b: longint); winapi;
begin
end;

procedure CcCdecl(a, b: longint); cdecl;
begin
end;

procedure CcCppdecl(a, b: longint); cppdecl;
begin
end;

procedure CcMwpascal(a, b: longint); mwpascal;
begin
end;

procedure CcPascal(a, b: longint); pascal;
begin
end;

procedure CcSafecall(a, b: longint); safecall;
begin
end;

procedure CcInterrupt; interrupt;
begin
end;

procedure CcInterruptWinapi; interrupt; winapi;
begin
end;

procedure CcInterruptRegister; interrupt; register;
begin
end;

procedure Fail(const AText: string);
begin
  writeln(StdErr, AText);
  inc(Failures);
end;

procedure CheckConvention(const AName: string; AExpected: longint);
var
  a: TDwarfAttribute;
begin
  a := GetNodeByName('DW_TAG_subprogram', AName).FindAttribute('DW_AT_calling_convention');
  if a = nil then
    Fail(AName + ': no DW_AT_calling_convention')
  else if StrToIntDef(a.Value, -1) <> AExpected then
    Fail(AName + ': DW_AT_calling_convention is ' + a.Value + ', expected ' + IntToStr(AExpected))
  else if a.Form <> 'DW_FORM_data1' then
    Fail(AName + ': DW_AT_calling_convention has form ' + a.Form);
end;

procedure CheckNoConvention(const AName: string);
var
  a: TDwarfAttribute;
begin
  a := GetNodeByName('DW_TAG_subprogram', AName).FindAttribute('DW_AT_calling_convention');
  if a <> nil then
    Fail(AName + ': DW_AT_calling_convention is ' + a.Value + ', expected none');
end;

begin
  CcRegister(1, 2);
  CcStdcall(1, 2);
  CcWinapi(1, 2);
  CcCdecl(1, 2);
  CcCppdecl(1, 2);
  CcMwpascal(1, 2);
  CcPascal(1, 2);
  CcSafecall(1, 2);
  if CodePointer(@CcInterrupt) = nil then
    Fail('CcInterrupt has no address');
  if CodePointer(@CcInterruptWinapi) = nil then
    Fail('CcInterruptWinapi has no address');
  if CodePointer(@CcInterruptRegister) = nil then
    Fail('CcInterruptRegister has no address');

  DumpDwarfInfo(@ResProc, '', PROG_NAME);
  CheckConvention('CcRegister', DW_CC_GNU_borland_fastcall_i386);
  CheckConvention('CcStdcall', DW_CC_BORLAND_stdcall);
{$ifdef win32}
  CheckConvention('CcWinapi', DW_CC_BORLAND_stdcall);
{$else win32}
  CheckNoConvention('CcWinapi');
{$endif win32}
  CheckNoConvention('CcCdecl');
  CheckNoConvention('CcCppdecl');
  CheckNoConvention('CcMwpascal');
  CheckConvention('CcPascal', DW_CC_nocall);
  CheckConvention('CcSafecall', DW_CC_nocall);
  CheckConvention('CcInterrupt', DW_CC_nocall);
  CheckConvention('CcInterruptWinapi', DW_CC_nocall);
  CheckConvention('CcInterruptRegister', DW_CC_nocall);
  if Failures <> 0 then
    halt(1);
  writeln('OK');
end.
