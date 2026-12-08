{ Tests for THTMLWriter of unit htmlwriter }
unit TCHTMLWriter;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, htmlelements, htmlwriter;

type

  { TTestHTMLWriter }

  TTestHTMLWriter = class(TTestCase)
  private
    FDoc: THTMLDocument;
    FWriter: THTMLWriter;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // Writes a document with a title and two paragraphs.
    procedure TestTitleAndParagraphs;
  end;

implementation

procedure TTestHTMLWriter.SetUp;

begin
  FDoc:=THTMLDocument.Create;
  FWriter:=THTMLWriter.Create(FDoc);
end;


procedure TTestHTMLWriter.TearDown;

begin
  FreeAndNil(FWriter);
  FreeAndNil(FDoc);
end;


procedure TTestHTMLWriter.TestTitleAndParagraphs;

begin
  FWriter.StartHTML;
  FWriter.StartHead;
  FWriter.Title('Test website');
  FWriter.EndHead;
  FWriter.StartBody;
  FWriter.Paragraph('test line 1');
  FWriter.Paragraph('test line 2');
  FWriter.EndBody;
  FWriter.EndHTML;
  AssertEquals('Document',
    '<html>'#13#10'<head>'#13#10'<title>'#13#10'Test website'#13#10'</title>'#13#10'</head>'#13#10+
    '<body>'#13#10'<p>'#13#10'test line 1'#13#10'</p>'#13#10'<p>'#13#10'test line 2'#13#10'</p>'#13#10+
    '</body>'#13#10'</html>'#13#10,
    FDoc.AsString);
end;


initialization
  RegisterTest(TTestHTMLWriter);
end.
