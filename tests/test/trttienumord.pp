program trttienumord;

{$mode objfpc}{$H+}
{$packenum 1}

{ Check that the type information of an enumeration with a negative value
  has a signed ordinal type, so that a published property of it reads back
  as the value it holds }

uses
  TypInfo;

type
  TNegSmall = (nsA = -1, nsB, nsC);
  TNegWord = (nwA = -129, nwB);
  TNegLong = (nlA = -32769, nlB);
  TPosSmall = (psA, psB);
  TNegSub = nsA..nsB;
  TPosSub = nsB..nsC;
{$push}
{$packenum 2}
  TPosWord = (pwA, pwB);
{$packenum 4}
  TPosLong = (plA, plB);
{$pop}

{$M+}
  TObj = class
  private
    fSmall: TNegSmall;
    fWide: TNegWord;
  published
    property Small: TNegSmall read fSmall write fSmall;
    property Wide: TNegWord read fWide write fWide;
  end;
{$M-}

var
  failed: longint = 0;

procedure check(ok: boolean; const what: string);
begin
  if not ok then
    begin
      writeln('failed: ', what);
      inc(failed);
    end;
end;

procedure checkordtype(info: PTypeInfo; want: TOrdType);
begin
  check(GetTypeData(info)^.OrdType = want, info^.Name + ': ordinal type ' + GetEnumName(TypeInfo(TOrdType), Ord(GetTypeData(info)^.OrdType)));
end;

var
  o: TObj;
begin
  checkordtype(TypeInfo(TNegSmall), otSByte);
  checkordtype(TypeInfo(TNegWord), otSWord);
  checkordtype(TypeInfo(TNegLong), otSLong);
  checkordtype(TypeInfo(TPosSmall), otUByte);
  checkordtype(TypeInfo(TPosWord), otUWord);
  checkordtype(TypeInfo(TPosLong), otULong);
  checkordtype(TypeInfo(TNegSub), otSByte);
  checkordtype(TypeInfo(TPosSub), otUByte);
  o := TObj.Create;
  try
    o.Small := nsA;
    o.Wide := nwA;
    { a name is looked up only for the right value: GetEnumName does not check its argument }
    if GetOrdProp(o, 'Small') = -1 then
      check(GetEnumProp(o, 'Small') = 'nsA', 'Small reads back as another name')
    else
      check(false, 'Small reads back as another value');
    if GetOrdProp(o, 'Wide') = -129 then
      check(GetEnumProp(o, 'Wide') = 'nwA', 'Wide reads back as another name')
    else
      check(false, 'Wide reads back as another value');
  finally
    o.Free;
  end;
  if failed <> 0 then
    halt(1);
  writeln('ok');
end.
