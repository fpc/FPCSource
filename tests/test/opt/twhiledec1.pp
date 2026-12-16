{ %OPT=-O2 }
{ "while i>0 do ... dec(i);" run as "if i>0 then repeat ... dec(i) until ..."
  must end where the while loop ends, whatever else changes i in the loop or
  however the body is entered: i can step from 1 past 0, or enter below 1 }
program twhiledec1;

{$mode objfpc}{$H+}{$modeswitch typehelpers}{$goto on}

uses
  uwhiledec1;

const
  Limit = 20;

type
  TCountHelper = type helper for longint
    procedure Zero;
    procedure Remember;
  end;

var
  gK: longint;
  gFailed: longint;
  gRemembered: plongint;

procedure ZeroGlobal;
begin
  gK:=0;
end;

procedure TCountHelper.Zero;
begin
  Self:=0;
end;

procedure TCountHelper.Remember;
begin
  gRemembered:=@Self;
end;

procedure ZeroRemembered;
begin
  gRemembered^:=0;
end;

procedure ZeroVar(var v: longint);
begin
  v:=0;
end;

{ the visit count each loop gives: Limit+1 means the loop did not stop }

function InnerDec(n, at: longint): longint;
var
  k: longint;
begin
  result:=0;
  k:=n;
  while k>0 do
    begin
      inc(result);
      if result>Limit then
        break;
      if k=at then
        dec(k);
      dec(k);
    end;
end;

function InnerAssign(n, at: longint): longint;
var
  k: longint;
begin
  result:=0;
  k:=n;
  while k>0 do
    begin
      inc(result);
      if result>Limit then
        break;
      if k=at then
        k:=0;
      dec(k);
    end;
end;

function DoubledDashes(s: ansistring): longint;
var
  k: longint;
begin
  result:=0;
  k:=length(s);
  while k>0 do
    begin
      inc(result);
      if result>Limit then
        break;
      if (k>0) and (k<length(s)) and (s[k]='-') and (s[k+1]='-') then
        begin
          delete(s,k,1);
          dec(k);
        end;
      dec(k);
    end;
end;

function ByVarParameter(n, at: longint): longint;
var
  k: longint;
begin
  result:=0;
  k:=n;
  while k>0 do
    begin
      inc(result);
      if result>Limit then
        break;
      if k=at then
        ZeroVar(k);
      dec(k);
    end;
end;

function ByPointer(n, at: longint): longint;
var
  k: longint;
  pk: plongint;
begin
  result:=0;
  k:=n;
  pk:=@k;
  while k>0 do
    begin
      inc(result);
      if result>Limit then
        break;
      if k=at then
        pk^:=0;
      dec(k);
    end;
end;

function ByNestedRoutine(n, at: longint): longint;
var
  k: longint;

  procedure ZeroK;
  begin
    k:=0;
  end;

begin
  result:=0;
  k:=n;
  while k>0 do
    begin
      inc(result);
      if result>Limit then
        break;
      if k=at then
        ZeroK;
      dec(k);
    end;
end;

function GlobalByCall(n, at: longint): longint;
begin
  result:=0;
  gK:=n;
  while gK>0 do
    begin
      inc(result);
      if result>Limit then
        break;
      if gK=at then
        ZeroGlobal;
      dec(gK);
    end;
end;

function ByAbsolute(n, at: longint): longint;
var
  k: longint;
  alias: longint absolute k;
begin
  result:=0;
  k:=n;
  while k>0 do
    begin
      inc(result);
      if result>Limit then
        break;
      if k=at then
        alias:=0;
      dec(k);
    end;
end;

function VarCounterByCall(var k: longint; at: longint): longint;
begin
  result:=0;
  while k>0 do
    begin
      inc(result);
      if result>Limit then
        break;
      if k=at then
        ZeroGlobal;
      dec(k);
    end;
end;

function ByHelperSelf(n, at: longint): longint;
var
  k: longint;
begin
  result:=0;
  k:=n;
  while k>0 do
    begin
      inc(result);
      if result>Limit then
        break;
      if k=at then
        k.Zero;
      dec(k);
    end;
end;

{ entered by a goto with k below 1: the body runs once and the test ends it }
function GotoIntoBody(n: longint): longint;
label
  inside;
var
  k: longint;
begin
  result:=0;
  k:=n;
  if k<0 then
    goto inside;
  while k>0 do
    begin
    inside:
      inc(result);
      if result>Limit then
        break;
      dec(k);
    end;
end;

{ k's address escapes through a method's Self before the loop, and a call
  in the loop writes through it }
function EscapedSelf(n, at: longint): longint;
var
  k: longint;
begin
  result:=0;
  k:=n;
  k.Remember;
  while k>0 do
    begin
      inc(result);
      if result>Limit then
        break;
      if k=at then
        ZeroRemembered;
      dec(k);
    end;
end;

{$if (defined(CPUI386) or defined(CPUX86_64)) and not defined(CPULLVM)}
{$asmmode intel}
{ entered by a jump in assembler with k below 1 }
function AsmLabelIntoBody(n: longint): longint;
label
  inside;
var
  k: longint;
begin
  result:=0;
  k:=n;
  if k<0 then
    asm
      jmp inside
    end;
  while k>0 do
    begin
      asm
      inside:
      end;
      inc(result);
      if result>Limit then
        break;
      dec(k);
    end;
end;
{$endif}

function Plain(n: longint): longint;
var
  k: longint;
begin
  result:=0;
  k:=n;
  while k>0 do
    begin
      inc(result);
      if result>Limit then
        break;
      dec(k);
    end;
end;

procedure Check(row, got, want: longint);
begin
  if got<>want then
    begin
      writeln('row ',row,': ',got,' visits, want ',want);
      if gFailed=0 then
        gFailed:=row;
    end;
end;

begin
  gFailed:=0;
  Check(1,InnerDec(3,1),3);
  Check(2,InnerDec(4,2),3);
  Check(3,InnerAssign(3,2),2);
  Check(4,DoubledDashes('--x'),3);
  Check(5,DoubledDashes('----'),3);
  Check(6,DoubledDashes('a-b'),3);
  Check(7,ByVarParameter(3,2),2);
  Check(8,ByPointer(3,2),2);
  Check(9,ByNestedRoutine(3,2),2);
  Check(10,GlobalByCall(3,2),2);
  Check(11,ByAbsolute(3,2),2);
  gK:=3;
  Check(12,VarCounterByCall(gK,2),2);
  Check(13,Plain(5),5);
  Check(14,Plain(0),0);
  Check(15,ByHelperSelf(3,2),2);
  Check(16,GotoIntoBody(-1),1);
  Check(17,UnitGlobalByCall(3,2,Limit),2);
  Check(18,EscapedSelf(3,2),2);
{$if (defined(CPUI386) or defined(CPUX86_64)) and not defined(CPULLVM)}
  { with LLVM each assembler block stands alone: no jump from one into another }
  Check(19,AsmLabelIntoBody(-1),1);
{$endif}
  if gFailed<>0 then
    halt(gFailed);
  writeln('ok');
end.
