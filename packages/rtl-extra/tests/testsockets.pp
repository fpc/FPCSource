{ %PUNIT }
{ %TARGET=linux,freebsd,openbsd,netbsd,dragonfly,darwin,solaris }
{ Unit tests of Sockets: the socket address records, and connections
  with fpAccept and fpAccept4. On Linux also the control messages of UnixSockets. }
program testsockets;

{$mode objfpc}{$H+}

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.PUnit, UnixApi.Base, System.Net.Sockets{$IFDEF LINUX}, UnixApi.Sockets{$ENDIF};
{$ELSE FPC_DOTTEDUNITS}
uses
  punit, BaseUnix, Sockets{$IFDEF LINUX}, UnixSockets{$ENDIF};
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


{$IFDEF LINUX}
// Checks CMSG_FIRSTHDR, CMSG_NXTHDR and CMSG_DATA on a hand-built control buffer
Function TestControlBuffer : TTestString;

var
  lBuf: array[0..255] of Byte;
  lMsg: msghdr;
  lFirst, lSecond: Pcmsghdr;

begin
  Result:='';
  FillChar(lBuf,SizeOf(lBuf),0);
  FillChar(lMsg,SizeOf(lMsg),0);
  lMsg.msg_control:=@lBuf;
  lMsg.msg_controllen:=2*CMSG_SPACE(4);
  lFirst:=CMSG_FIRSTHDR(@lMsg);
  AssertEquals('CMSG_FIRSTHDR returns the start of msg_control',Pointer(@lBuf),Pointer(lFirst));
  lFirst^.cmsg_len:=CMSG_LEN(4);
  AssertEquals('CMSG_DATA points right after the header',Pointer(PByte(@lBuf)+SizeOf(cmsghdr)),Pointer(CMSG_DATA(lFirst)));
  lSecond:=CMSG_NXTHDR(@lMsg,lFirst);
  AssertEquals('CMSG_NXTHDR returns the second header',Pointer(PByte(@lBuf)+CMSG_SPACE(4)),Pointer(lSecond));
  lSecond^.cmsg_len:=CMSG_LEN(4);
  AssertNull('CMSG_NXTHDR returns nil after the last header',CMSG_NXTHDR(@lMsg,lSecond));
  lMsg.msg_controllen:=CMSG_SPACE(4);
  AssertNull('CMSG_NXTHDR returns nil when no room is left for a next header',CMSG_NXTHDR(@lMsg,lFirst));
  lMsg.msg_controllen:=2*CMSG_SPACE(4);
  lFirst^.cmsg_len:=SizeOf(cmsghdr)-1;
  AssertNull('CMSG_NXTHDR returns nil for a cmsg_len shorter than the header',CMSG_NXTHDR(@lMsg,lFirst));
  lFirst^.cmsg_len:=2*CMSG_SPACE(4)+1;
  AssertNull('CMSG_NXTHDR returns nil for a cmsg_len past the buffer end',CMSG_NXTHDR(@lMsg,lFirst));
  lMsg.msg_controllen:=SizeOf(cmsghdr)-1;
  AssertNull('CMSG_FIRSTHDR returns nil for a buffer shorter than a header',CMSG_FIRSTHDR(@lMsg));
end;


// Sends a datagram over ::1 and reads the IPV6_PKTINFO and IPV6_HOPLIMIT control messages
Function TestPacketInfo : TTestString;

const
  Payload: AnsiString = 'packet info';

type
  in6_pktinfo = record
    ipi6_addr: in6_addr;
    ipi6_ifindex: cuint;
  end;
  Pin6_pktinfo = ^in6_pktinfo;

var
  lRx, lTx, lOne: cint;
  lAddr, lFrom: TInetSockAddr6;
  lLen: TSockLen;
  lData: array[0..63] of AnsiChar;
  lControl: array[0..255] of Byte;
  lIov: iovec;
  lMsg: msghdr;
  lCmsg: Pcmsghdr;
  lCount: Integer;
  lPktInfo, lHopLimit: Boolean;
  lInfo: Pin6_pktinfo;

begin
  Result:='';
  lRx:=fpSocket(AF_INET6,SOCK_DGRAM,0);
  if lRx<0 then
    begin
    Ignore('IPv6 sockets not available');
    Exit;
    end;
  FillChar(lAddr,SizeOf(lAddr),0);
  lAddr.sin6_family:=AF_INET6;
  lAddr.sin6_addr.u6_addr8[15]:=1;
  if fpBind(lRx,@lAddr,SizeOf(lAddr))<>0 then
    begin
    CloseSocket(lRx);
    Ignore('Cannot bind to ::1');
    Exit;
    end;
  lLen:=SizeOf(lAddr);
  AssertEquals('fpGetSockName',0,fpGetSockName(lRx,@lAddr,@lLen));
  lOne:=1;
  AssertEquals('fpSetSockOpt IPV6_RECVPKTINFO',0,fpSetSockOpt(lRx,IPPROTO_IPV6,IPV6_RECVPKTINFO,@lOne,SizeOf(lOne)));
  AssertEquals('fpSetSockOpt IPV6_RECVHOPLIMIT',0,fpSetSockOpt(lRx,IPPROTO_IPV6,IPV6_RECVHOPLIMIT,@lOne,SizeOf(lOne)));
  lTx:=fpSocket(AF_INET6,SOCK_DGRAM,0);
  AssertEquals('fpSendTo ::1',Int64(Length(Payload)),
    Int64(fpSendTo(lTx,PAnsiChar(Payload),Length(Payload),0,@lAddr,SizeOf(lAddr))));
  FillChar(lData,SizeOf(lData),0);
  FillChar(lControl,SizeOf(lControl),0);
  lIov.iov_base:=@lData;
  lIov.iov_len:=SizeOf(lData);
  FillChar(lMsg,SizeOf(lMsg),0);
  lMsg.msg_name:=@lFrom;
  lMsg.msg_namelen:=SizeOf(lFrom);
  lMsg.msg_iov:=@lIov;
  lMsg.msg_iovlen:=1;
  lMsg.msg_control:=@lControl;
  lMsg.msg_controllen:=SizeOf(lControl);
  AssertEquals('recvmsg returns the datagram length',Int64(Length(Payload)),Int64(recvmsg(lRx,@lMsg,0)));
  AssertTrue('recvmsg returns the payload',AnsiString(PAnsiChar(@lData))=Payload);
  lCount:=0;
  lPktInfo:=False;
  lHopLimit:=False;
  lCmsg:=CMSG_FIRSTHDR(@lMsg);
  while lCmsg<>nil do
    begin
    Inc(lCount);
    if (lCmsg^.cmsg_level=IPPROTO_IPV6) and (lCmsg^.cmsg_type=IPV6_PKTINFO) then
      begin
      lPktInfo:=True;
      lInfo:=Pin6_pktinfo(CMSG_DATA(lCmsg));
      AssertTrue('IPV6_PKTINFO destination is ::1',
        (lInfo^.ipi6_addr.u6_addr8[15]=1) and (lInfo^.ipi6_addr.u6_addr32[0]=0));
      AssertTrue('IPV6_PKTINFO has an interface index',lInfo^.ipi6_ifindex>0);
      end
    else if (lCmsg^.cmsg_level=IPPROTO_IPV6) and (lCmsg^.cmsg_type=IPV6_HOPLIMIT) then
      begin
      lHopLimit:=True;
      AssertTrue('IPV6_HOPLIMIT is positive',Pcint(CMSG_DATA(lCmsg))^>0);
      end;
    lCmsg:=CMSG_NXTHDR(@lMsg,lCmsg);
    end;
  AssertTrue('IPV6_PKTINFO control message received',lPktInfo);
  AssertTrue('IPV6_HOPLIMIT control message received',lHopLimit);
  AssertEquals('Control messages walked with CMSG_NXTHDR',2,lCount);
  CloseSocket(lTx);
  CloseSocket(lRx);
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
{$IFDEF LINUX}
  Suite:=AddSuite('UnixSockets');
  AddTest('ControlBuffer',@TestControlBuffer,Suite);
  AddTest('PacketInfo',@TestPacketInfo,Suite);
{$ENDIF}
  StopOnFailure:=True;
  RunAllSysTests;
end.
