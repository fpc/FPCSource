{ %PUNIT }
{ %TARGET=linux,freebsd,openbsd,netbsd,dragonfly,darwin,solaris }
{ Unit tests of Sockets: the socket address records, and connections
  with fpAccept and fpAccept4. }
program testsockets;

{$mode objfpc}{$H+}

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.PUnit, UnixApi.Base, System.Net.Sockets;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit, BaseUnix, Sockets;
{$ENDIF FPC_DOTTEDUNITS}


// Checks the offset of a field
procedure CheckOffset(const aName: string; aExpected: Integer; aField: Pointer);

begin
  AssertEquals('Offset of '+aName,aExpected,Int64(PtrUInt(aField)));
end;


Function TestAddressLayout : TTestString;

begin
  Result:='';
{$IFDEF BSD}
  AssertEquals('Size of sa_family_t',1,SizeOf(sa_family_t));
  CheckOffset('sin_family',1,@PInetSockAddr(nil)^.sin_family);
  CheckOffset('sa_family',1,@PSockAddr(nil)^.sa_family);
{$ELSE}
  AssertEquals('Size of sa_family_t',2,SizeOf(sa_family_t));
  CheckOffset('sin_family',0,@PInetSockAddr(nil)^.sin_family);
  CheckOffset('sa_family',0,@PSockAddr(nil)^.sa_family);
{$ENDIF}
  AssertEquals('Size of TInetSockAddr',16,SizeOf(TInetSockAddr));
  CheckOffset('sin_port',2,@PInetSockAddr(nil)^.sin_port);
  CheckOffset('sin_addr',4,@PInetSockAddr(nil)^.sin_addr);
  AssertEquals('Size of TInetSockAddr6',28,SizeOf(TInetSockAddr6));
end;


// Returns a socket that listens on a free port of 127.0.0.1, and its address in aAddr
function Listen(aFlags: cint; out aAddr: TInetSockAddr): cint;

var
  lLen: TSockLen;

begin
  Result:=fpSocket(AF_INET,SOCK_STREAM or aFlags,0);
  AssertTrue('fpSocket',Result>=0);
  FillChar(aAddr,SizeOf(aAddr),0);
  aAddr.sin_family:=AF_INET;
  aAddr.sin_addr:=StrToNetAddr('127.0.0.1');
  AssertEquals('fpBind',0,fpBind(Result,@aAddr,SizeOf(aAddr)));
  FillChar(aAddr,SizeOf(aAddr),0);
  lLen:=SizeOf(aAddr);
  AssertEquals('fpGetSockName',0,fpGetSockName(Result,@aAddr,@lLen));
  AssertEquals('fpListen',0,fpListen(Result,4));
end;


// Returns a socket that is connected to aAddr
function Connect(const aAddr: TInetSockAddr): cint;

begin
  Result:=fpSocket(AF_INET,SOCK_STREAM,0);
  AssertTrue('fpSocket of the client',Result>=0);
  AssertEquals('fpConnect',0,fpConnect(Result,@aAddr,SizeOf(aAddr)));
end;


Function TestConnect : TTestString;

var
  lListener, lClient, lAccepted: cint;
  lAddr, lPeer: TInetSockAddr;
  lLen: TSockLen;

begin
  Result:='';
  lListener:=Listen(0,lAddr);
  AssertEquals('fpGetSockName returns the family',AF_INET,lAddr.sin_family);
  AssertTrue('fpGetSockName returns the bound address',NetAddrToStr(lAddr.sin_addr)='127.0.0.1');
  AssertTrue('fpGetSockName returns a port',lAddr.sin_port<>0);
  lClient:=Connect(lAddr);
  FillChar(lPeer,SizeOf(lPeer),0);
  lLen:=SizeOf(lPeer);
  lAccepted:=fpAccept(lListener,@lPeer,@lLen);
  AssertTrue('fpAccept',lAccepted>=0);
  AssertTrue('fpAccept returns the address of the client',NetAddrToStr(lPeer.sin_addr)='127.0.0.1');
  CloseSocket(lAccepted);
  CloseSocket(lClient);
  CloseSocket(lListener);
end;


{$IFNDEF DARWIN}
// Checks the close-on-exec and non-blocking flags of aSocket
procedure CheckFlags(const aName: string; aSocket: cint; aCloseOnExec, aNonBlocking: Boolean);

const
  CloseOnExec = 1;

begin
  AssertEquals(aName+': close-on-exec',aCloseOnExec,(FpFcntl(aSocket,F_GETFD) and CloseOnExec)<>0);
  AssertEquals(aName+': non-blocking',aNonBlocking,(FpFcntl(aSocket,F_GETFL) and O_NONBLOCK)<>0);
end;


// Connects to aListener and checks the socket that fpAccept4 returns with aFlags
procedure CheckAccept4(const aName: string; aListener: cint; const aAddr: TInetSockAddr; aFlags: cint; aSet: Boolean);

var
  lClient, lAccepted: cint;
  lPeer: TInetSockAddr;
  lLen: TSockLen;

begin
  lClient:=Connect(aAddr);
  FillChar(lPeer,SizeOf(lPeer),0);
  lLen:=SizeOf(lPeer);
  lAccepted:=fpAccept4(aListener,@lPeer,@lLen,aFlags);
  AssertTrue(aName+': fpAccept4',lAccepted>=0);
  CheckFlags(aName,lAccepted,aSet,aSet);
  AssertEquals(aName+': the family of the client',AF_INET,lPeer.sin_family);
  CloseSocket(lAccepted);
  CloseSocket(lClient);
end;


Function TestAccept4 : TTestString;

var
  lListener: cint;
  lAddr: TInetSockAddr;

begin
  Result:='';
  lListener:=Listen(SOCK_CLOEXEC,lAddr);
  CheckFlags('fpSocket with SOCK_CLOEXEC',lListener,True,False);
  CheckAccept4('Without flags',lListener,lAddr,0,False);
  CheckAccept4('With SOCK_CLOEXEC and SOCK_NONBLOCK',lListener,lAddr,SOCK_CLOEXEC or SOCK_NONBLOCK,True);
  CloseSocket(lListener);
end;
{$ENDIF}


var
  Suite : PSuite;

begin
  Suite:=AddSuite('Sockets');
  AddTest('AddressLayout',@TestAddressLayout,Suite);
  AddTest('Connect',@TestConnect,Suite);
{$IFNDEF DARWIN}
  AddTest('Accept4',@TestAccept4,Suite);
{$ENDIF}
  StopOnFailure:=True;
  RunAllSysTests;
end.
