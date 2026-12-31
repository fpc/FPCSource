{ %target=linux,darwin,freebsd }
{ %needlibrary }

{ a library that uses cwstring and clocale does not change the locale of the program that loads it, and goes by
  the locale of the user itself }
program tlib12b;

{$mode objfpc}{$h+}
{$linklib c}

uses
  sysutils, dynlibs;

const
  LibName = 'libtlib12a.'+SharedSuffix;
  Locale = {$ifdef darwin}'en_US.UTF-8'{$else}'C.UTF-8'{$endif};
  LC_ALL = {$ifdef linux}6{$else}0{$endif};

type
  TCodePage = function: longint;
  TUpper = function(c: longint): longint;

function setenv(name, value: pansichar; overwrite: longint): longint; cdecl; external;
function setlocale(category: longint; locale: pansichar): pansichar; cdecl; external;
function uselocale(locale: pointer): pointer; cdecl; external;

var
  h: TLibHandle;
  LocaleOfThread: pointer;
  Installed: boolean;

function Proc(const Name: string): pointer;
begin
  Result:=GetProcAddress(h,Name);
  if not assigned(Result) then
    halt(2);
end;

procedure Check(ok: boolean; n: longint);
begin
  if ok then
    exit;
  writeln('error ',n);
  halt(n);
end;

begin
  setenv('LC_ALL',Locale,1);
  Installed:=assigned(setlocale(LC_ALL,Locale));
  setlocale(LC_ALL,'C');
  LocaleOfThread:=uselocale(nil);
  h:=LoadLibrary(ExtractFilePath(ParamStr(0))+LibName);
  if h=NilHandle then
    halt(1);
  Check(ansistring(setlocale(LC_ALL,nil))='C',3);
  if Installed then
    begin
      Check(TUpper(Proc('UpperWide'))($E4)=$C4,4);
{$ifndef freebsd}
      { a library finds no environment variables there, so the code page is ASCII }
      Check(TCodePage(Proc('CodePage'))()=CP_UTF8,5);
      Check(TUpper(Proc('UpperAnsi'))($C3A4)=$C384,6);
{$endif freebsd}
    end;
  Check(uselocale(nil)=LocaleOfThread,7);
  writeln('ok');
end.
