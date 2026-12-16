{ %skiptarget=qnx,wdosx,palmos,macosclassic,embedded,zxspectrum,msxdos,amstradcpc,ps1 }
{ A Variant holding a decimal (VT_DECIMAL) is a plain value: it is copied
  and cleared as its sixteen bytes, as an OLE variant is, and so can be
  assigned, passed, overwritten and released }
program tvardecimalcopy;

{$mode objfpc}

uses
  varutils, variants;

var
  gKept: variant;

procedure Check(ok: boolean; code: longint);
begin
  if not ok then
    begin
      writeln('error ',code);
      halt(code);
    end;
end;

{ fills the fourteen bytes after the type: scale 4, negative, high 32 bits
  and low 64 bits each distinct, in the target's byte order }
procedure FillDecimal(p: pbyte);
const
  hi32: longword = $01020304;
  lo64: qword = $1122334455667788;
begin
  p[0]:=4;
  p[1]:=$80;
  { p need not be aligned }
  Move(hi32,p[2],SizeOf(hi32));
  Move(lo64,p[6],SizeOf(lo64));
end;

procedure MakeDecimal(out d: TVarData);
begin
  FillChar(d,SizeOf(d),0);
  d.vtype:=varDecimal;
  FillDecimal(@d.vbytes);
end;

function SameDecimal(const d: TVarData): boolean;
var
  e: TVarData;
begin
  MakeDecimal(e);
  result:=(d.vtype=varDecimal) and (CompareByte(d.vbytes,e.vbytes,SizeOf(d.vbytes))=0);
end;

procedure TakeValue(v: variant);
begin
  Check(SameDecimal(TVarData(v)),20);
end;

var
  src, dest: TVarData;
  v, w: variant;
  arr, arr2: array of variant;
begin
  { the VarUtils calls }
  MakeDecimal(src);
  VariantInit(dest);
  Check(VariantCopy(dest,src)=VAR_OK,1);
  Check(SameDecimal(dest),2);
  Check(VariantClear(dest)=VAR_OK,3);
  Check(dest.vtype=varEmpty,4);
  { a decimal has no conversion to a UnicodeString: refused, not read as a
    string (one whose low 64 bits are zero would read as an empty one) }
  VariantInit(src);
  src.vtype:=varDecimal;
  src.vbytes[0]:=1;
  VariantInit(dest);
  Check(VariantChangeTypeEx(dest,src,0,0,varUString)<>VAR_OK,8);

  { a Variant holding one }
  MakeDecimal(TVarData(v));
  w:=v;
  Check(SameDecimal(TVarData(w)),10);
  TakeValue(v);
  SetLength(arr,2);
  arr[0]:=v;
  arr2:=copy(arr);
  Check(SameDecimal(TVarData(arr2[0])),11);
  arr:=nil;
  arr2:=nil;
  VarClear(w);
  Check(TVarData(w).vtype=varEmpty,12);
  v:=5;
  Check(v=5,13);
  { left for the program's finalization to release }
  MakeDecimal(TVarData(gKept));
  writeln('ok');
end.
