{
    This file is part of the Free Component Library
    Copyright (c) 2024 by Michael Van Canneyt michael@freepascal.org

    YAML round-trip demo: read a YAML file and write it again,
    preserving comments, styles and layout - or normalizing them.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
program yamlfmt;

{$mode objfpc}{$H+}

uses sysutils, classes, fpyaml.types, fpyaml.scanner, fpyaml.data, fpyaml.parser, fpyaml.writer;

procedure Usage(aError : Boolean);

begin
  Writeln('Usage : ',ExtractFileName(ParamStr(0)),' [options] inputfile [outputfile]');
  Writeln('Reads a YAML file and writes it again. Without outputfile, the result is written to standard output.');
  Writeln('Options:');
  Writeln('  -n    normalize: do not use the indentation and scalar notation of the input');
  Writeln('  -c    remove comments and blank lines');
  Writeln('  -j    accept JSON Lines: flow collections on separate lines are separate documents');
  Writeln('  -s    always write the document start marker (---)');
  Writeln('  -l    do not indent sequences in mappings (with -n)');
  Writeln('  -i N  indentation to use, if not known from the input (default 2)');
  Halt(Ord(aError));
end;

var
  lInput,lOutput,S : String;
  lParseOptions : TYAMLParserOptions;
  lWriteOptions : TYAMLWriterOptions;
  lIndent,I : Integer;
  lYAML : TYAMLStream;
  lText : TYAMLString;
  lOut : TStream;

begin
  lInput:='';
  lOutput:='';
  lParseOptions:=[];
  lWriteOptions:=[];
  lIndent:=2;
  I:=1;
  While I<=ParamCount do
    begin
    S:=ParamStr(I);
    if S='-h' then
      Usage(False)
    else if S='-n' then
      Include(lWriteOptions,ywoIgnoreSourceFormat)
    else if S='-c' then
      begin
      Include(lParseOptions,ypoSkipComments);
      Include(lWriteOptions,ywoSkipComments);
      end
    else if S='-j' then
      Include(lParseOptions,ypoFlowDocumentsByNewline)
    else if S='-s' then
      Include(lWriteOptions,ywoExplicitDocumentStart)
    else if S='-l' then
      Include(lWriteOptions,ywoIndentlessSequences)
    else if S='-i' then
      begin
      Inc(I);
      lIndent:=StrToIntDef(ParamStr(I),2);
      end
    else if lInput='' then
      lInput:=S
    else
      lOutput:=S;
    Inc(I);
    end;
  if lInput='' then
    Usage(True);
  try
    lYAML:=YAMLFromFile(lInput,lParseOptions);
    try
      lText:=YAMLToString(lYAML,lWriteOptions,lIndent);
    finally
      lYAML.Free;
    end;
    if lOutput<>'' then
      lOut:=TFileStream.Create(lOutput,fmCreate)
    else
      lOut:=THandleStream.Create(StdOutputHandle);
    try
      if lText<>'' then
        lOut.WriteBuffer(lText[1],Length(lText));
    finally
      lOut.Free;
    end;
  except
    on E : EYAMLScanner do
      begin
      Writeln(StdErr,lInput,': ',E.Message);
      Halt(1);
      end;
    on E : EYAMLParser do
      begin
      Writeln(StdErr,lInput,': ',E.Message);
      Halt(1);
      end;
  end;
end.
