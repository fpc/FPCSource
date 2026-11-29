{
    Console demo: a report of countries grouped by initial letter, exported to
    a PDF document with an outline of the groups and the larger countries.
}
program pdfoutline;

{$mode objfpc}{$H+}

uses
  Classes, SysUtils, fpTTF, fpreport, fpreportpdfexport;

type

  { TOutlineDemo }

  TOutlineDemo = class
  private
    FCountries: TStringList;
    FData: TFPReportUserData;
    FReport: TFPReport;
    procedure DataEOF(Sender: TObject; var aEOF: Boolean);
    procedure DataNames(Sender: TObject; aList: TStrings);
    procedure DataValue(Sender: TObject; const aName: String; var aValue: Variant);
    procedure CountryOutlineText(Sender: TFPReportCustomBand; var aText: String);
    function AddMemo(aBand: TFPReportCustomBand; aLeft, aWidth: TFPReportUnits; const aText: String): TFPReportMemo;
    procedure CreateReport;
  public
    constructor Create;
    destructor Destroy; override;
    // Run the report and save it as PDF in aFileName, with aExpandLevel outline levels expanded
    procedure Execute(const aFileName: String; aExpandLevel: Integer);
  end;

const
  // Countries with a smaller population get no outline entry
  MinOutlinePopulation = 10000000;

{ TOutlineDemo }

constructor TOutlineDemo.Create;

var
  sl: TStringList;

begin
  FCountries:=TStringList.Create;
  sl:=FCountries;
  {$I countries.inc}
  FCountries.Sort;
  FData:=TFPReportUserData.Create(nil);
  FData.Name:='data';
  FData.OnGetEOF:=@DataEOF;
  FData.OnGetNames:=@DataNames;
  FData.OnGetValue:=@DataValue;
  FReport:=TFPReport.Create(nil);
end;


destructor TOutlineDemo.Destroy;

begin
  FreeAndNil(FReport);
  FreeAndNil(FData);
  FreeAndNil(FCountries);
  inherited Destroy;
end;


procedure TOutlineDemo.DataEOF(Sender: TObject; var aEOF: Boolean);

begin
  aEOF:=FData.RecNo>FCountries.Count;
end;


procedure TOutlineDemo.DataNames(Sender: TObject; aList: TStrings);

begin
  aList.Add('country');
  aList.Add('population');
end;


procedure TOutlineDemo.DataValue(Sender: TObject; const aName: String; var aValue: Variant);

begin
  if aName='country' then
    aValue:=FCountries.Names[FData.RecNo-1]
  else if aName='population' then
    aValue:=FCountries.ValueFromIndex[FData.RecNo-1];
end;


procedure TOutlineDemo.CountryOutlineText(Sender: TFPReportCustomBand; var aText: String);

begin
  if StrToInt64(FCountries.ValueFromIndex[FData.RecNo-1])<MinOutlinePopulation then
    aText:='';
end;


function TOutlineDemo.AddMemo(aBand: TFPReportCustomBand; aLeft, aWidth: TFPReportUnits; const aText: String): TFPReportMemo;

begin
  Result:=TFPReportMemo.Create(aBand);
  Result.Layout.SetPosition(aLeft,1,aWidth,6);
  Result.Text:=aText;
end;


procedure TOutlineDemo.CreateReport;

var
  lPage: TFPReportPage;
  lTitle: TFPReportTitleBand;
  lGroup: TFPReportGroupHeaderBand;
  lData: TFPReportDataBand;
  lFooter: TFPReportPageFooterBand;
  lMemo: TFPReportMemo;

begin
  FReport.Title:='Countries by initial letter';
  lPage:=TFPReportPage.Create(FReport);
  lPage.PageSize.PaperName:='A4';
  lPage.Margins.Left:=20;
  lPage.Margins.Top:=20;
  lPage.Margins.Right:=20;
  lPage.Margins.Bottom:=20;
  lPage.Font.Name:='LiberationSans';
  lPage.Data:=FData;

  lTitle:=TFPReportTitleBand.Create(lPage);
  lTitle.Layout.Height:=20;
  lTitle.OutlineText:='Introduction';
  lMemo:=AddMemo(lTitle,0,170,'Countries by initial letter');
  lMemo.Layout.Height:=12;
  lMemo.UseParentFont:=False;
  lMemo.Font.Name:='LiberationSans-Bold';
  lMemo.Font.Size:=18;

  lGroup:=TFPReportGroupHeaderBand.Create(lPage);
  lGroup.Layout.Height:=12;
  lGroup.Data:=FData;
  lGroup.GroupCondition:='copy(data.country,1,1)';
  lGroup.ReprintedHeader:=[rsPage];
  lGroup.OutlineText:='Letter [copy(data.country,1,1)]';
  lMemo:=AddMemo(lGroup,0,100,'[copy(data.country,1,1)]');
  lMemo.Layout.Top:=3;
  lMemo.UseParentFont:=False;
  lMemo.Font.Name:='LiberationSans-Bold';
  lMemo.Font.Size:=14;

  lData:=TFPReportDataBand.Create(lPage);
  lData.Layout.Height:=8;
  lData.Data:=FData;
  lData.OutlineText:='[data.country]';
  lData.OnGetOutlineText:=@CountryOutlineText;
  AddMemo(lData,10,100,'[data.country]');
  lMemo:=AddMemo(lData,110,50,'[formatfloat(''#,##0'',StrToFloat(data.population))]');
  lMemo.TextAlignment.Horizontal:=taRightJustified;

  lFooter:=TFPReportPageFooterBand.Create(lPage);
  lFooter.Layout.Height:=10;
  AddMemo(lFooter,130,40,'Page [PageNo] of [PAGECOUNT]');
end;


procedure TOutlineDemo.Execute(const aFileName: String; aExpandLevel: Integer);

var
  lExport: TFPReportExportPDF;

begin
  CreateReport;
  FReport.RunReport;
  lExport:=TFPReportExportPDF.Create(nil);
  try
    lExport.FileName:=aFileName;
    lExport.OutlineExpandLevel:=aExpandLevel;
    FReport.RenderReport(lExport);
  finally
    lExport.Free;
  end;
end;


var
  lDemo: TOutlineDemo;
  lFileName: String;

begin
  if (ParamCount>0) and ((ParamStr(1)='-h') or (ParamStr(1)='--help')) then
    begin
    Writeln('Usage: ',ExtractFileName(ParamStr(0)),' [filename [expandlevel]]');
    Writeln('  filename     PDF file to create, default pdfoutline.pdf');
    Writeln('  expandlevel  number of outline levels shown expanded, -1 for all, default 0');
    Halt(0);
    end;
  lFileName:='pdfoutline.pdf';
  if ParamCount>0 then
    lFileName:=ParamStr(1);
  gTTFontCache.SearchPath.Add(ExtractFilePath(ParamStr(0))+'fonts');
  gTTFontCache.SearchPath.Add('fonts');
  gTTFontCache.BuildFontCache;
  PaperManager.RegisterStandardSizes;
  lDemo:=TOutlineDemo.Create;
  try
    lDemo.Execute(lFileName,StrToIntDef(ParamStr(2),0));
    Writeln('Created ',lFileName);
  finally
    lDemo.Free;
  end;
end.
