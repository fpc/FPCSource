{ TWriter.WriteVariant writes unsigned integers, UnicodeStrings and values of custom
  variant types, and TReader.ReadVariant reads them back }
program tvarstream1;

{$mode objfpc}{$H+}

uses
  {$ifdef unix}{$ifndef darwin}cwstring,{$endif}{$endif}
  classes, sysutils, variants;

type
  TTextType = class(TCustomVariantType)
    procedure Clear(var V: TVarData); override;
    procedure Copy(var Dest: TVarData; const Source: TVarData; const Indirect: Boolean); override;
    procedure CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType); override;
  end;

  { converts to nothing }
  TStubbornType = class(TTextType)
    procedure CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType); override;
  end;

  THolder = class(TComponent)
  private
    FValue: Variant;
  published
    property Value: Variant read FValue write FValue;
  end;

var
  Failures: LongInt = 0;

procedure TTextType.Clear(var V: TVarData);
begin
  V.VType:=varEmpty;
end;

procedure TTextType.Copy(var Dest: TVarData; const Source: TVarData; const Indirect: Boolean);
begin
  Dest:=Source;
end;

procedure TTextType.CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType);
var
  Text: Variant;
begin
  Text:='value '+IntToStr(Source.VInteger);
  FillChar(Dest,SizeOf(Dest),0);
  VarCast(Variant(Dest),Text,aVarType);
end;

procedure TStubbornType.CastTo(var Dest: TVarData; const Source: TVarData; const aVarType: TVarType);
begin
  RaiseCastError;
end;

{ aType: what an integer comes back as; 0 for a text }
procedure Check(const aName: string; const aValue: Variant; const aText: UnicodeString; aType: TVarType);
var
  Source, Target: THolder;
  Stream: TMemoryStream;
  Got: UnicodeString;
begin
  Source:=THolder.Create(nil);
  Target:=THolder.Create(nil);
  Stream:=TMemoryStream.Create;
  try
    try
      Source.Value:=aValue;
      Stream.WriteComponent(Source);
      Stream.Position:=0;
      Stream.ReadComponent(Target);
      Got:=Target.Value;
      if aType=0 then
        aType:=varOleStr;
      if (Got<>aText) or (VarType(Target.Value)<>aType) then
        begin
          WriteLn('FAIL ',aName,': read back ',Got,', type ',VarType(Target.Value));
          Inc(Failures);
        end;
    except
      on E: Exception do
        begin
          WriteLn('FAIL ',aName,': ',E.ClassName,' ',E.Message);
          Inc(Failures);
        end;
    end;
  finally
    Stream.Free;
    Target.Free;
    Source.Free;
  end;
end;

{ through the text form, as a form file is }
procedure CheckText(const aName: string; const aText: WideString);
var
  Source, Target: THolder;
  Stream, Text, Stream2: TMemoryStream;
begin
  Source:=THolder.Create(nil);
  Target:=THolder.Create(nil);
  Stream:=TMemoryStream.Create;
  Text:=TMemoryStream.Create;
  Stream2:=TMemoryStream.Create;
  try
    try
      Source.Value:=aText;
      Stream.WriteComponent(Source);
      Stream.Position:=0;
      ObjectBinaryToText(Stream,Text);
      Text.Position:=0;
      ObjectTextToBinary(Text,Stream2);
      Stream2.Position:=0;
      Stream2.ReadComponent(Target);
      if WideString(Target.Value)<>aText then
        begin
          WriteLn('FAIL ',aName,': another text');
          Inc(Failures);
        end;
    except
      on E: Exception do
        begin
          WriteLn('FAIL ',aName,': ',E.ClassName,' ',E.Message);
          Inc(Failures);
        end;
    end;
  finally
    Stream2.Free;
    Text.Free;
    Stream.Free;
    Target.Free;
    Source.Free;
  end;
end;

procedure CheckRefused(const aName: string; const aValue: Variant);
var
  Source: THolder;
  Stream: TMemoryStream;
begin
  Source:=THolder.Create(nil);
  Stream:=TMemoryStream.Create;
  try
    try
      Source.Value:=aValue;
      Stream.WriteComponent(Source);
      WriteLn('FAIL ',aName,': written');
      Inc(Failures);
    except
      on E: EWriteError do ;
      on E: Exception do
        begin
          WriteLn('FAIL ',aName,': ',E.ClassName,' ',E.Message);
          Inc(Failures);
        end;
    end;
  finally
    Stream.Free;
    Source.Free;
  end;
end;

var
  TextType, StubbornType: TCustomVariantType;
  V: Variant;
  W: Word;
begin
  Check('varByte 200',VarAsType(200,varByte),'200',varInteger);
  Check('varWord 60000',VarAsType(60000,varWord),'60000',varInteger);
  Check('varLongWord 5',VarAsType(5,varLongWord),'5',varInteger);
  Check('varLongWord 2147483647',VarAsType(2147483647,varLongWord),'2147483647',varInteger);
  Check('varLongWord 2147483648',VarAsType(2147483648,varLongWord),'2147483648',varInt64);
  Check('varLongWord 4294967295',VarAsType(4294967295,varLongWord),'4294967295',varInt64);
  V:=UnicodeString('a'#$20AC'b');
  if VarType(V)<>varUString then
    V:=VarAsType(V,varUString);
  Check('varUString',V,'a'#$20AC'b',0);
  { these were written before }
  Check('varInteger',VarAsType(-7,varInteger),'-7',varInteger);
  Check('varOleStr',VarAsType('abc',varOleStr),'abc',0);
  CheckText('255 characters through the text form',StringOfChar('x',255));
  CheckText('256 characters through the text form',StringOfChar('x',256));

  V:=Unassigned;
  W:=9;
  TVarData(V).VType:=varWord or varByRef;
  TVarData(V).VPointer:=@W;
  Check('varWord by reference',V,'9',varInteger);
  TVarData(V).VType:=varEmpty;

  TextType:=TTextType.Create;
  StubbornType:=TStubbornType.Create;
  TVarData(V).VType:=TextType.VarType;
  TVarData(V).VInteger:=42;
  Check('a custom type',V,'value 42',0);
  TVarData(V).VType:=StubbornType.VarType;
  CheckRefused('a custom type without a text',V);
  TVarData(V).VType:=varError;
  CheckRefused('varError',V);
  TVarData(V).VType:=varEmpty;
  CheckRefused('an array of varInteger',VarArrayCreate([0,1],varInteger));
  CheckRefused('an array of varByte',VarArrayCreate([0,1],varByte));
  StubbornType.Free;
  TextType.Free;

  if Failures<>0 then
    Halt(1);
  WriteLn('ok');
end.
