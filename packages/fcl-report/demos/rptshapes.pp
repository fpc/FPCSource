unit rptshapes;


{$mode objfpc}{$H+}
{$I demos.inc}

interface

uses
  Classes,
  SysUtils,
  fpreport,
{$IFDEF USEPOLYGON}
  reportpolygon,
{$ENDIF}
  udapp;

type

  { TShapesDemo }

  TShapesDemo = class(TReportDemoApp)
  protected
    procedure   CreateReportDesign; override;
  public
    Class function Description : string; override;
  end;


implementation

uses
  fpTTF;

{ TShapesDemo }

procedure TShapesDemo.CreateReportDesign;
var
  p: TFPReportPage;
  TitleBand: TFPReportTitleBand;
  Memo: TFPReportMemo;
  Shape: TFPReportShape;
{$IFDEF USEPOLYGON}
  Poly : TReportPolygon;
{$ENDIF}
begin
  Inherited;
  rpt.Author := 'Graeme Geldenhuys';
  rpt.Title := 'FPReport Demo 6 - Shapes';

  p := TFPReportPage.Create(rpt);
  p.Orientation := poPortrait;
  p.PageSize.PaperName := 'A4';
  { page margins }
  p.Margins.Left := 30;
  p.Margins.Top := 20;
  p.Margins.Right := 30;
  p.Margins.Bottom := 20;
  p.Font.Name := 'LiberationSans';

  TitleBand := TFPReportTitleBand.Create(p);
  TitleBand.Layout.Height := 200;
  {$ifdef ColorBands}
  TitleBand.Frame.Shape := fsRectangle;
  TitleBand.Frame.BackgroundColor := clReportTitleSummary;
  {$endif}

  Memo := TFPReportMemo.Create(TitleBand);
  Memo.Layout.Left := 40;
  Memo.Layout.Top := 0;
  Memo.Layout.Width := 100;
  Memo.Layout.Height := 20;
  Memo.Text := 'Demo 6 - Shapes';
  Memo.UseParentFont := False;
  Memo.Font.Size := 24;

  Shape := TFPReportShape.Create(TitleBand);
  Shape.Layout.Left := 0;
  Shape.Layout.Top := 40;
  Shape.Layout.Width := 40;
  Shape.Layout.Height := 25;
  Shape.ShapeType := stEllipse;
  Shape.Frame.Shape := fsRectangle;
  Shape.Frame.BackgroundColor := TFPReportColor($E0E0E0);

  Shape := TFPReportShape.Create(TitleBand);
  Shape.Layout.Left := 55;
  Shape.Layout.Top := 40;
  Shape.Layout.Width := 40;
  Shape.Layout.Height := 25;
  Shape.ShapeType := stCircle;
  Shape.Color:=clRed;
  Shape.Frame.Shape := fsRectangle;
  Shape.Frame.BackgroundColor := TFPReportColor($E0E0E0);

  Shape := TFPReportShape.Create(TitleBand);
  Shape.Layout.Left := 110;
  Shape.Layout.Top := 40;
  Shape.Layout.Width := 40;
  Shape.Layout.Height := 25;
  Shape.ShapeType := stLine;
//  Shape.Orientation := orNorth;
//  Shape.Orientation := orSouth;
//  Shape.Orientation := orEast;
//  Shape.Orientation := orWest;
//  Shape.Orientation := orNorthWest;
//  Shape.Orientation := orSouthEast;
//  Shape.Orientation := orNorthEast;
  Shape.Orientation := orSouthWest;
  Shape.Frame.Shape := fsRectangle;
  Shape.Frame.BackgroundColor := TFPReportColor($E0E0E0);

  Shape := TFPReportShape.Create(TitleBand);
  Shape.Layout.Left := 0;
  Shape.Layout.Top := 75;
  Shape.Layout.Width := 40;
  Shape.Layout.Height := 25;
  Shape.ShapeType := stSquare;
  Shape.Frame.Shape := fsRectangle;
  Shape.Frame.BackgroundColor := TFPReportColor($E0E0E0);

  Shape := TFPReportShape.Create(TitleBand);
  Shape.Layout.Left := 55;
  Shape.Layout.Top := 75;
  Shape.Layout.Width := 40;
  Shape.Layout.Height := 25;
  Shape.ShapeType := stTriangle;
//  Shape.Orientation := orNorth;
//  Shape.Orientation := orSouth;
//  Shape.Orientation := orEast;
//  Shape.Orientation := orWest;
  Shape.Orientation := orNorthEast;
//  Shape.Orientation := orSouthWest;
//  Shape.Orientation := orSouthEast;
//  Shape.Orientation := orNorthWest;
  Shape.Frame.Shape := fsRectangle;
  Shape.Frame.BackgroundColor := TFPReportColor($E0E0E0);

  Shape := TFPReportShape.Create(TitleBand);
  Shape.Layout.Left := 110;
  Shape.Layout.Top := 75;
  Shape.Layout.Width := 40;
  Shape.Layout.Height := 25;
  Shape.ShapeType := stRoundedRect;
  Shape.Color:=clBlue;
//  Shape.CornerRadius := 2;
  Shape.Frame.Shape := fsRectangle;
  Shape.Frame.BackgroundColor := TFPReportColor($E0E0E0);

{$IFDEF USEPOLYGON}
  Poly := TReportPolygon.Create(TitleBand);
  Poly.Layout.Left := 0;
  Poly.Layout.Top := 110;
  Poly.Layout.Width := 40;
  Poly.Layout.Height := 25;
  Poly.Corners:=5;
  Poly.Color:=clRed;
  Poly.LineWidth:=2;
  Poly.Frame.Shape := fsRectangle;
  Poly.Frame.BackgroundColor := TFPReportColor($E0E0E0);
{$ENDIF}

end;

class function TShapesDemo.Description: string;
begin
  Result:='Demo showing support for shapes';
end;



end.

