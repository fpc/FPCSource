{
    This file is part of the Free Component Library (FCL)
    Copyright (c) 2014 by Michael Van Canneyt

    This unit generates PDF files, without dependencies on GUI libraries.
    (Based on original ideas from the fpGUI pdf generator by Jean-Marc Levecque
     <jmarc.levecque@jmlesite.web4me.fr>)

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.


    LOCALISATION NOTICE:
       Most of the string constants in this unit should NOT be localised,
       as they are specific constants used in the PDF Specification document.
       If you do localise anything, make sure you know what you are doing.

 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpPDF;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}

{ enable compiler define for extra console debug output }
{.$define gdebug}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes,
  System.SysUtils,
  System.StrUtils,
  System.Contnrs,
  FpImage, FpImage.FpUnitOfMeasure,
  FpImage.Reader.JPEG, FpImage.Reader.PNG, FpImage.Reader.Bitmap, // these are required for auto image-handler functionality
  System.ZLib.Zstream,
  FpPdf.Ttf.Parser,
  FpPdf.Ttf.Subsetter,
  FpPdf.FontTextMapping;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes,
  SysUtils,
  StrUtils,
  contnrs,
  fpImage, FpUnitOfMeasure,
  FPReadJPEG, FPReadPNG, FPReadBMP, // these are required for auto image-handler functionality
  zstream,
  fpparsettf,
  fpTTFSubsetter,
  FPFontTextMapping;
{$ENDIF FPC_DOTTEDUNITS}

Const
  { Some popular predefined colors. Channel format is: RRGGBB }
  clPDFNone    = $1FFFFFFF;   // empty: no color
  clBlack   = $000000;
  clWhite   = $FFFFFF;
  clBlue    = $0000FF;
  clGreen   = $008000;
  clRed     = $FF0000;
  clAqua    = $00FFFF;
  clMagenta = $FF00FF;
  clYellow  = $FFFF00;
  clLtGray  = $C0C0C0;
  clMaroon  = $800000;
  clOlive   = $808000;
  clDkGray  = $808080;
  clTeal    = $008080;
  clNavy    = $000080;
  clPurple  = $800080;
  clLime    = $00FF00;
  clWaterMark = $F0F0F0;

  //MaxM: since now TPDFUnitOfMeasure = FpUnitOfMeasure.TUnitOfMeasure we declare constants here so
  //      packages using fcl-pdf will not have to add the FpUnitOfMeasure unit in the uses section
  uomInches = {$IFDEF FPC_DOTTEDUNITS}FpImage.{$endif}FpUnitOfMeasure.uomInches;
  uomMillimeters = {$IFDEF FPC_DOTTEDUNITS}FpImage.{$endif}FpUnitOfMeasure.uomMillimeters;
  uomCentimeters = {$IFDEF FPC_DOTTEDUNITS}FpImage.{$endif}FpUnitOfMeasure.uomCentimeters;
  uomPixels = {$IFDEF FPC_DOTTEDUNITS}FpImage.{$endif}FpUnitOfMeasure.uomPixels;

type
  TPDFPaperType = (ptCustom, ptA4, ptA5, ptLetter, ptLegal, ptExecutive, ptComm10, ptMonarch, ptDL, ptC5, ptB5);
  TPDFPaperOrientation = (ppoPortrait,ppoLandscape);
  TPDFPenStyle = (ppsSolid,ppsDash,ppsDot,ppsDashDot,ppsDashDotDot);
  TPDFLineCapStyle = (plcsButtCap, plcsRoundCap, plcsProjectingSquareCap);
  TPDFLineJoinStyle = (pljsMiterJoin, pljsRoundJoin, pljsBevelJoin);
  TPDFPageLayout = (lSingle, lTwo, lContinuous);
  TPDFUnitOfMeasure = {$IFDEF FPC_DOTTEDUNITS}FpImage.{$endif}FpUnitOfMeasure.TUnitOfMeasure;

  TPDFOption = (poOutLine, poCompressText, poCompressFonts, poCompressImages, poUseRawJPEG, poNoEmbeddedFonts,
    poPageOriginAtTop, poSubsetFont, poMetadataEntry, poNoTrailerID, poUseImageTransparency,poUTF16info);
  TPDFOptions = set of TPDFOption;

  // Text alignment of form fields (/Q: 0=Left, 1=Centered, 2=Right)
  TPDFAcroTextAlignment = (atoLeft, atoCenter, atoRight);
  // Standard font families usable in form fields
  TPDFAcroFontFamily = (affHelvetica, affCourier, affTimes);
  // Border style of form fields (/BS /S)
  TPDFAcroBorderStyle = (absSolid, absDashed, absBeveled, absInset, absUnderline);

  EPDF = Class(Exception);

  // forward declarations
  TPDFDocument = class;
  TPDFAnnot = class;
  TPDFAnnotList = class;
  TPDFLineStyleDef = class;
  TPDFPage = class;

  TARGBColor = Cardinal;
  TPDFFloat = Single;

  TPDFGoToDestMode = (
    gdmFixedTop,  // new, corrected behaviour: explicit /XYZ 0 <pageheight> 0 -
                  // always jumps to the top of the target page, on every viewer
    gdmLegacy     // original AddInternalLink behaviour: writes the malformed
                  // '/D[N]' construct used by fcl-pdf before this fix; kept
                  // only for strict backward compatibility with external
                  // tools that may depend on the exact previous byte output
  );

  {$IF FPC_FULLVERSION < 30000}
  RawByteString = type AnsiString;
  {$ENDIF}

  TPDFDimensions = record
    T,L,R,B: TPDFFloat;
  end;


  TPDFPaper = record
    H, W: TPDFFloat;
    Printable: TPDFDimensions;
  end;


  TPDFCoord = record
    X,Y: TPDFFloat;
  end;


  TPDFCoordArray = array of TPDFCoord;

  { We use a special 3x3 matrix for transformations of coordinates. As the
    only allowed transformations are translations and scalations, we need a
    matrix with the following content ([x,y] is a variable):
        [0,0]   0   [2,0]
          0   [1,1] [2,1]
          0     0     1
    [0,0]: X scalation
    [2,0]: X translation
    [1,1]: Y scalation
    [2,1]: Y translation
  }
  TPDFMatrix = object
    _00, _20, _11, _21: TPDFFloat;
    function Transform(APoint: TPDFCoord): TPDFCoord; overload;
    function Transform(X, Y: TPDFFloat): TPDFCoord; overload;
    function ReverseTransform(APoint: TPDFCoord): TPDFCoord;
    procedure SetXScalation(const AValue: TPDFFloat);
    procedure SetYScalation(const AValue: TPDFFloat);
    procedure SetXTranslation(const AValue: TPDFFloat);
    procedure SetYTranslation(const AValue: TPDFFloat);
  end;

  // CharWidth array of standard PDF fonts
  TPDFFontWidthArray = array[0..255] of integer;

  TDashArray = array of TPDFFloat;

  { A transformation matrix, using the names & order as the cm operator uses them.
    It maps a point to x' = A*x + C*y + E and y' = B*x + D*y + F.
    TPDFMatrix above is the same matrix without rotation or skew:
    The fields map as:
    _00 is A,
    _11 is D,
    _20 is E
    _21 is F
    It has no B or C because both are zero.
    A page places what is drawn on it with TPDFMatrix;
    This one is written into the content stream by TPDFPage.ConcatMatrix,
    and by the matrix of a form or a pattern. }
  TPDFTransformMatrix = record
    // Horizontal scale
    A: TPDFFloat;
    // Vertical skew
    B: TPDFFloat;
    // Horizontal skew
    C: TPDFFloat;
    // Vertical scale
    D: TPDFFloat;
    // Horizontal translation.
    E: TPDFFloat;
    // Vertical translation.
    F: TPDFFloat;
  end;

  { Blending modes: How a drawing is combined with what is under it. }
  TPDFBlendMode = (pbmNormal, pbmMultiply, pbmScreen, pbmOverlay, pbmDarken,
    pbmLighten, pbmColorDodge, pbmColorBurn, pbmHardLight, pbmSoftLight,
    pbmDifference, pbmExclusion);

  { What a soft mask reads }
  TPDFSoftMaskKind = (psmNone, psmAlpha, psmLuminosity);

  { The geometry a shading paints along: an axis or a pair of circles. }
  TPDFShadingKind = (pshAxial, pshRadial);

  { One colour of a shading, between [0..1].
    A shading in grey uses the level from the red channel. }
  TPDFShadingStop = record
    Offset : TPDFFloat;
    Color  : TARGBColor;
  end;
  TPDFShadingStopArray = array of TPDFShadingStop;

  TPDFObject = class(TObject)
  Protected
    Class Function FloatStr(F: TPDFFloat) : String;
    procedure Write(const AStream: TStream); virtual;
    Class procedure WriteString(const AValue: RawByteString; AStream: TStream);
  public
    Constructor Create(Const ADocument : TPDFDocument); virtual; overload;
  end;


  TPDFDocumentObject = Class(TPDFObject)
  Private
    FDocument : TPDFDocument;
    FLineCapStyle: TPDFLineCapStyle;
  Public
    Constructor Create(Const ADocument : TPDFDocument); override; overload;
    Procedure SetWidth(AWidth : TPDFFloat; AStream : TStream);
    Property Document : TPDFDocument Read FDocument ;
  end;


  TPDFBoolean = class(TPDFDocumentObject)
  private
    FValue: Boolean;
  protected
    procedure Write(const AStream: TStream); override;
  public
    constructor Create(Const ADocument : TPDFDocument; const AValue: Boolean);overload;
  end;

  // The PDF null object
  TPDFNull = class(TPDFDocumentObject)
  protected
    procedure Write(const AStream: TStream); override;
  end;


  TPDFMoveTo = class(TPDFDocumentObject)
  private
    FPos : TPDFCoord;
  protected
    procedure Write(const AStream: TStream); override;
  public
    class function Command(APos: TPDFCoord): String;
    class function Command(AX,AY: TPDFFloat): String;
    constructor Create(Const ADocument : TPDFDocument; const AX,AY : TPDFFloat);overload;
    constructor Create(Const ADocument : TPDFDocument; const APos : TPDFCoord);overload;
  end;


  TPDFResetPath = class(TPDFDocumentObject)
  protected
    procedure   Write(const AStream: TStream); override;
  public
    class function Command: string;
  end;


  TPDFClosePath = class(TPDFDocumentObject)
  protected
    procedure   Write(const AStream: TStream); override;
  public
    class function Command: string;
  end;


  TPDFStrokePath = class(TPDFDocumentObject)
  protected
    procedure   Write(const AStream: TStream); override;
  public
    class function Command: string;
  end;

  { TPDFClipPath }

  TPDFClipPath = class(TPDFDocumentObject)
  protected
    procedure   Write(const AStream: TStream); override;
  public
    class function Command: string;
  end;


  TPDFPushGraphicsStack = class(TPDFDocumentObject)
  protected
    procedure   Write(const AStream: TStream); override;
  public
    class function Command: string;
  end;


  TPDFPopGraphicsStack = class(TPDFDocumentObject)
  protected
    procedure   Write(const AStream: TStream); override;
  public
    class function Command: string;
  end;


  TPDFInteger = class(TPDFDocumentObject)
  private
    FInt: integer;
  protected
    procedure Inc;
    procedure Write(const AStream: TStream); override;
  public
    constructor Create(Const ADocument : TPDFDocument; const AValue: integer);overload;
    property Value: integer read FInt write FInt;
  end;

  { TPDFFloatObject }

  TPDFFloatObject = class(TPDFDocumentObject)
  private
    FValue: TPDFFloat;
  protected
    procedure Write(const AStream: TStream); override;
  public
    constructor Create(const ADocument : TPDFDocument; const AValue: TPDFFloat);overload;
    property Value: TPDFFloat read FValue write FValue;
  end;

  TPDFReference = class(TPDFDocumentObject)
  private
    FValue: integer;
  protected
    procedure Write(const AStream: TStream); override;
  public
    constructor Create(Const ADocument : TPDFDocument; Const AValue: integer);overload;
    property Value: integer read FValue write FValue;
  end;


  TPDFName = class(TPDFDocumentObject)
  private
    FName : string;
    FMustEscape: boolean;
    function  ConvertCharsToHex: string;
  protected
    procedure Write(const AStream: TStream); override;
  public
    constructor Create(Const ADocument : TPDFDocument; const AValue: string; const AMustEscape: boolean = True); overload;
    property Name : String read FName;
    property MustScape: boolean read FMustEscape;
  end;


  TPDFAbstractString = class(TPDFDocumentObject)
  protected
    FFontIndex: integer;
    // These symbols must be preceded by a backslash:  "(", ")", "\"
    function InsertEscape(const AValue: string): string;
  public
    property FontIndex: integer read FFontIndex;
  end;


  { TPDFString }

  TPDFString = class(TPDFAbstractString)
  private
    FValue: AnsiString;
    FCPValue : RawByteString;
    function GetCPValue: RAwByteString;
  protected
    procedure Write(const AStream: TStream); override;
  public
    constructor Create(Const ADocument : TPDFDocument; const AValue: String); overload;
    property Value: AnsiString read FValue;
    property CPValue : RAwByteString Read GetCPValue;
  end;

  TPDFUTF16String = class(TPDFAbstractString)
  private
    FValue: UnicodeString;
  protected
    procedure Write(const AStream: TStream); override;
  public
    constructor Create(Const ADocument : TPDFDocument; const AValue: UnicodeString; const AFontIndex : Integer); overload;
    property    Value: UnicodeString read FValue;
  end;

  { TPDFRawHexString }

  TPDFRawHexString = class(TPDFDocumentObject)
  private
    FValue: String;
  protected
    procedure Write(const AStream: TStream); override;
  public
    constructor Create(Const ADocument : TPDFDocument; const AValue: String); overload;
    property    Value: String read FValue;
  end;

  TPDFUTF8String = class(TPDFAbstractString)
  private
    FValue: UTF8String;
    { Remap each character to the equivalent dictionary character code }
    function RemapedText: AnsiString;
  protected
    procedure Write(const AStream: TStream); override;
  public
    constructor Create(Const ADocument : TPDFDocument; const AValue: UTF8String; const AFontIndex: integer); overload;
    property    Value: UTF8String read FValue;
  end;

  { Is useful to populate an array with free-form space separated values. This
    class is similar to TPDFString, except it doesn't wrap the string content with
    '(' and ')' symbols and doesn't escape the content. }
  TPDFFreeFormString = class(TPDFAbstractString)
  private
    FValue: string;
  protected
    procedure   Write(const AStream: TStream); override;
  public
    constructor Create(Const ADocument: TPDFDocument; const AValue: string); overload;
    property    Value: string read FValue;
  end;


  TPDFArray = class(TPDFDocumentObject)
  private
    FArray: TFPObjectList;
  protected
    procedure Write(const AStream: TStream); override;
    procedure AddItem(const AValue: TPDFObject);
    // Add integers in S as TPDFInteger elements to the array
    Procedure AddIntArray(S : String);
    procedure AddFreeFormArrayValues(Const S: string);
  public
    constructor Create(Const ADocument : TPDFDocument); override;
    destructor Destroy; override;
  end;


  TPDFStream = class(TPDFDocumentObject)
  private
    FCompressionProhibited: Boolean;
    FItems: TFPObjectList;
  protected
    procedure Write(const AStream: TStream); override;
    procedure AddItem(const AValue: TPDFObject);
  public
    constructor Create(Const ADocument : TPDFDocument; OwnsObjects : Boolean = True); overload;
    destructor Destroy; override;
    property CompressionProhibited: Boolean read FCompressionProhibited write FCompressionProhibited;
  end;

  { TPDFMemoryStream }

  TPDFMemoryStream = class(TPDFDocumentObject)
  private
    FBuffer: TMemoryStream;
  protected
    procedure Write(const AStream: TStream); override;
  public
    constructor Create(Const ADocument : TPDFDocument; AStream: TStream); overload;
    destructor Destroy; override;
  end;

  TPDFEmbeddedFont = class(TPDFDocumentObject)
  private
    FTxtFont: integer;
    FTxtSize: string;
    FPage: TPDFPage;
    FSimulateBold, FSimulateItalic: Boolean;
    function    GetPointSize: integer;
    function    GetFontSize: TPDFFloat;
  protected
    procedure Write(const AStream: TStream); override;
    class function WriteEmbeddedFont(const ADocument: TPDFDocument; const Src: TMemoryStream; const AStream: TStream): int64;
    class function WriteEmbeddedSubsetFont(const ADocument: TPDFDocument; const AFontNum: integer; const AOutStream: TStream): int64;
  public
    constructor Create(const ADocument: TPDFDocument;const APage: TPDFPage; const AFont: integer; const ASize: string); overload;
    constructor Create(const ADocument: TPDFDocument;const APage: TPDFPage; const AFont: integer; const ASize: TPDFFloat; const ASimulateBold, ASimulateItalic: Boolean); overload;
    property    FontIndex: integer read FTxtFont;
    property    PointSize: integer read GetPointSize;
    property    FontSize: TPDFFloat read GetFontSize;
    property    Page: TPDFPage read FPage;
    property    SimulateBold: Boolean read FSimulateBold;
    property    SimulateItalic: Boolean read FSimulateItalic;
  end;


  TPDFBaseText = class(TPDFDocumentObject)
  private
    FX: TPDFFloat;
    FY: TPDFFloat;
    FFont: TPDFEmbeddedFont;
    FDegrees: single;
    FUnderline: boolean;
    FColor: TARGBColor;
    FStrikeThrough: boolean;
  public
    constructor Create(const ADocument: TPDFDocument); override;
    property    X: TPDFFloat read FX write FX;
    property    Y: TPDFFloat read FY write FY;
    property    Font: TPDFEmbeddedFont read FFont write FFont;
    property    Degrees: single read FDegrees write FDegrees;
    property    Underline: boolean read FUnderline write FUnderline;
    property    Color: TARGBColor read FColor write FColor;
    property    StrikeThrough: boolean read FStrikeThrough write FStrikeThrough;
  end;


  TPDFText = class(TPDFBaseText)
  private
    FString: TPDFString;
    function    GetTextWidth: single;
    function    GetTextHeight: single;
  protected
    procedure   Write(const AStream: TStream); override;
  public
    constructor Create(const ADocument: TPDFDocument; const AX, AY: TPDFFloat; const AText: AnsiString; const AFont: TPDFEmbeddedFont; const ADegrees: single; const AUnderline: boolean; const AStrikethrough: boolean); overload;
    destructor  Destroy; override;
    property    Text: TPDFString read FString;
  end;


  TPDFUTF8Text = class(TPDFBaseText)
  private
    FString: TPDFUTF8String;
  protected
    procedure   Write(const AStream: TStream); override;
  public
    constructor Create(const ADocument: TPDFDocument; const AX, AY: TPDFFloat; const AText: UTF8String; const AFont: TPDFEmbeddedFont; const ADegrees: single; const AUnderline: boolean; const AStrikethrough: boolean); overload;
    destructor  Destroy; override;
    property    Text: TPDFUTF8String read FString;
  end;

  TPDFUTF16Text = class(TPDFBaseText)
  private
    FString: TPDFUTF16String;
  protected
    procedure   Write(const AStream: TStream); override;
  public
    constructor Create(const ADocument: TPDFDocument; const AX, AY: TPDFFloat; const AText: UnicodeString; const AFont: TPDFEmbeddedFont; const ADegrees: single; const AUnderline: boolean; const AStrikethrough: boolean); overload;
    destructor  Destroy; override;
    property    Text: TPDFUTF16String read FString;
  end;


  TPDFLineSegment = class(TPDFDocumentObject)
  private
    FWidth: TPDFFloat;
    FStroke: boolean;
    P1, p2: TPDFCoord;
  protected
    procedure Write(const AStream: TStream); override;
  public
    Class Function Command(APos : TPDFCoord) : String; overload;
    Class Function Command(x1, y1 : TPDFFloat) : String; overload;
    Class Function Command(APos1, APos2 : TPDFCoord) : String; overload;
    constructor Create(Const ADocument : TPDFDocument; const AWidth, X1,Y1, X2,Y2: TPDFFloat; const AStroke: Boolean = True); overload;
  end;


  TPDFRectangle = class(TPDFDocumentObject)
  private
    FWidth: TPDFFloat;
    FTopLeft: TPDFCoord;
    FDimensions: TPDFCoord;
    FFill: Boolean;
    FStroke: Boolean;
  protected
    procedure Write(const AStream: TStream); override;
  public
    constructor Create(const ADocument: TPDFDocument; const APosX, APosY, AWidth, AHeight, ALineWidth: TPDFFloat; const AFill, AStroke: Boolean);overload;
  end;


  TPDFRoundedRectangle = class(TPDFDocumentObject)
  private
    FWidth: TPDFFloat;
    FBottomLeft: TPDFCoord;
    FDimensions: TPDFCoord;
    FFill: Boolean;
    FStroke: Boolean;
    FRadius: TPDFFloat;
  protected
    procedure   Write(const AStream: TStream); override;
  public
    constructor Create(const ADocument: TPDFDocument; const APosX, APosY, AWidth, AHeight, ARadius, ALineWidth: TPDFFloat; const AFill, AStroke: Boolean);overload;
  end;


  TPDFCurveC = class(TPDFDocumentObject)
  private
    FCtrl1, FCtrl2, FTo: TPDFCoord;
    FWidth: TPDFFloat;
    FStroke: Boolean;
  protected
    procedure Write(const AStream: TStream); override;
  public
    Class Function Command(Const xCtrl1, yCtrl1, xCtrl2, yCtrl2, xTo, yTo: TPDFFloat): String; overload;
    Class Function Command(Const ACtrl1, ACtrl2, ATo3: TPDFCoord): String; overload;
    constructor Create(Const ADocument : TPDFDocument; const xCtrl1, yCtrl1, xCtrl2, yCtrl2, xTo, yTo, AWidth: TPDFFloat; AStroke: Boolean = True);overload;
    constructor Create(Const ADocument : TPDFDocument; const ACtrl1, ACtrl2, ATo3: TPDFCoord; AWidth: TPDFFloat; AStroke: Boolean = True);overload;
  end;


  TPDFCurveV = class(TPDFDocumentObject)
  private
    FP2,FP3: TPDFCoord;
    FWidth: TPDFFloat;
    FStroke : Boolean;
  protected
    procedure Write(const AStream: TStream); override;
  public
    constructor Create(Const ADocument : TPDFDocument; const X2,Y2,X3,Y3,AWidth : TPDFFloat;AStroke: Boolean = True);overload;
    constructor Create(Const ADocument : TPDFDocument; const AP2,AP3 : TPDFCoord; AWidth: TPDFFloat;AStroke: Boolean = True);overload;
  end;


  TPDFCurveY = class(TPDFDocumentObject)
  private
    FP1,FP3: TPDFCoord;
    FWidth: TPDFFloat;
    FStroke : Boolean;
  protected
    procedure Write(const AStream: TStream); override;
  public
    constructor Create(Const ADocument : TPDFDocument; const X1,Y1,X3,Y3,AWidth : TPDFFloat;AStroke: Boolean = True);overload;
    constructor Create(Const ADocument : TPDFDocument; const AP1,AP3 : TPDFCoord; AWidth: TPDFFloat;AStroke: Boolean = True);overload;
  end;


  TPDFEllipse = class(TPDFDocumentObject)
  private
    FCenter,
    FDimensions: TPDFCoord;
    FFill : Boolean;
    FStroke : Boolean;
    FLineWidth : TPDFFloat;
  protected
    procedure Write(const AStream: TStream); override;
  public
    constructor Create(Const ADocument : TPDFDocument; const APosX, APosY, AWidth, AHeight, ALineWidth: TPDFFloat; const AFill : Boolean = True; AStroke: Boolean = True);overload;
  end;


  TPDFSurface = class(TPDFDocumentObject)
  private
    FPoints: TPDFCoordArray;
    FFill : Boolean;
    FClose : Boolean;
  protected
    procedure Write(const AStream: TStream); override;
  public
    constructor Create(Const ADocument : TPDFDocument; const APoints: TPDFCoordArray; AClose : Boolean; AFill : Boolean = True); overload;
  end;


  TPDFImage = class(TPDFDocumentObject)
  private
    FNumber: integer;
    FPos: TPDFCoord;
    FSize: TPDFCoord;
  protected
    procedure Write(const AStream: TStream); override;
  public
    constructor Create(Const ADocument : TPDFDocument; const ALeft, ABottom, AWidth, AHeight: TPDFFloat; ANumber: integer); overload;
  end;


  TPDFLineStyle = class(TPDFDocumentObject)
  private
    FStyle: TPDFPenStyle;
    FPhase: integer;
    FLineWidth: TPDFFloat;
    FLineMask: string;
  protected
    procedure Write(const AStream: TStream);override;
  public
    constructor Create(Const ADocument : TPDFDocument; AStyle: TPDFPenStyle; APhase: integer; ALineWidth: TPDFFloat); overload;
    constructor Create(const ADocument : TPDFDocument; ADashArray: TDashArray; APhase: integer; ALineWidth: TPDFFloat); overload;
  end;


  TPDFCapStyle = class(TPDFDocumentObject)
  private
    FStyle: TPDFLineCapStyle;
  protected
    procedure Write(const AStream: TStream); override;
  public
    constructor Create(const ADocument: TPDFDocument; AStyle: TPDFLineCapStyle); overload;
  end;


  TPDFJoinStyle = class(TPDFDocumentObject)
  private
    FStyle: TPDFLineJoinStyle;
  protected
    procedure Write(const AStream: TStream); override;
  public
    constructor Create(const ADocument: TPDFDocument; AStyle: TPDFLineJoinStyle); overload;
  end;


  TPDFMiterLimit = class(TPDFDocumentObject)
  private
    FMiterLimit: TPDFFloat;
  protected
    procedure Write(const AStream: TStream); override;
  public
    constructor Create(const ADocument: TPDFDocument; AMiterLimit: TPDFFloat); overload;
  end;


  TPDFColor = class(TPDFDocumentObject)
  private
    FRed: string;
    FGreen: string;
    FBlue: string;
    FStroke: Boolean;
    FColor: TARGBColor;
  protected
    procedure Write(const AStream: TStream);override;
  public
    class function Command(const AStroke: boolean; const AColor: TARGBColor): string;
    constructor Create(Const ADocument : TPDFDocument; const AStroke: Boolean; AColor: TARGBColor); overload;
    property    Color: TARGBColor read FColor;
  end;


  TPDFDictionaryItem = class(TPDFDocumentObject)
  private
    FKey: TPDFName;
    FObj: TPDFObject;
  protected
    procedure Write(const AStream: TStream);override;
  public
    constructor Create(Const ADocument : TPDFDocument; const AKey: string; const AValue: TPDFObject);
    destructor Destroy; override;
    Property Value : TPDFObject Read FObj;
  end;


  TPDFDictionary = class(TPDFDocumentObject)
  private
    FElements: TFPObjectList; // list of TPDFDictionaryItem
    function GetE(AIndex : Integer): TPDFDictionaryItem;
    function GetEC: Integer;
    function GetV(AIndex : Integer): TPDFObject;
  protected
    procedure AddElement(const AKey: string; const AValue: TPDFObject);
    procedure AddName(const AKey,AName : String; const AMustEscape: boolean = True);
    procedure AddInteger(const AKey : String; AInteger : Integer);
    procedure AddReference(const AKey : String; AReference : Integer);
    procedure AddString(const AKey: string; const AString : AnsiString);
    procedure AddString(const AKey: string; const AString : UnicodeString);
    function IndexOfKey(const AValue: string): integer;
    procedure Write(const AStream: TStream); override;
    procedure WriteDictionary(const AObject: integer; const AStream: TStream);
  public
    constructor Create(Const ADocument : TPDFDocument); override;
    destructor Destroy; override;
    Function LastElement : TPDFDictionaryItem;
    Function LastValue : TPDFObject;
    Function FindElement(Const AKey : String) : TPDFDictionaryItem;
    Function FindValue(Const AKey : String) : TPDFObject;
    Function ElementByName(Const AKey : String) : TPDFDictionaryItem;
    Function ValueByName(Const AKey : String) : TPDFObject;
    Property Elements[AIndex : Integer] : TPDFDictionaryItem Read GetE;
    Property Values[AIndex : Integer] : TPDFObject Read GetV;
    Property ElementCount : Integer Read GetEC;
  end;


  TPDFXRef = class(TPDFDocumentObject)
  private
    FOffset: integer;
    FDict: TPDFDictionary;
    FStream: TPDFStream;
  protected
    procedure Write(const AStream: TStream);override;
  public
    constructor Create(Const ADocument : TPDFDocument); override;
    destructor Destroy; override;
    property Offset: integer read FOffset write FOffset;
    Property Dict : TPDFDictionary Read FDict;
  end;


  TPDFInfos = Class(TPersistent)
  private
    FApplicationName: String;
    FAuthor: String;
    FCreationDate: TDateTime;
    FProducer: String;
    FTitle: String;
    FKeywords: String;
  public
    constructor Create; virtual;
    Property Author : String Read FAuthor Write FAuthor;
    Property Title : String Read FTitle Write FTitle;
    Property ApplicationName : String Read FApplicationName Write FApplicationName;
    Property Producer : String Read FProducer Write FProducer;
    Property CreationDate : TDateTime Read FCreationDate Write FCreationDate;
    Property Keywords : String read FKeywords write FKeywords;
  end;


  { When the WriteXXX() and DrawXXX() methods specify coordinates, they do it as
    per the PDF specification, from the bottom-left. }

  { TPDFPage }

  TPDFPage = Class(TPDFDocumentObject)
  private
    FObjects : TObjectList;
    FOrientation: TPDFPaperOrientation;
    FPaper: TPDFPaper;
    FPaperType: TPDFPaperType;
    FUnitOfMeasure: TPDFUnitOfMeasure;
    FMatrix: TPDFMatrix;
    FAnnots: TPDFAnnotList;
    FLastFont: TPDFEmbeddedFont;
    FLastFontColor: TARGBColor;
    procedure CalcPaperSize;
    function GetO(AIndex : Integer): TPDFObject;
    function GetObjectCount: Integer;
    function CreateAnnotList: TPDFAnnotList; virtual;
    procedure SetOrientation(AValue: TPDFPaperOrientation);
    procedure SetPaper(AValue: TPDFPaper);
    procedure SetPaperType(AValue: TPDFPaperType);
    procedure AddTextToLookupLists(AText: UTF8String);
    procedure SetUnitOfMeasure(AValue: TPDFUnitOfMeasure);
  protected
    procedure AdjustMatrix; virtual;
    procedure DoUnitConversion(var APoint: TPDFCoord); virtual;
    procedure CreateStdFontText(X, Y: TPDFFloat; AText: AnsiString; const AFont: TPDFEmbeddedFont; const ADegrees: single; const AUnderline: boolean; const AStrikethrough: boolean); virtual;
    procedure CreateTTFFontText(X, Y: TPDFFloat; AText: UTF8String; const AFont: TPDFEmbeddedFont; const ADegrees: single; const AUnderline: boolean; const AStrikethrough: boolean); virtual;
  Public
    Constructor Create(Const ADocument : TPDFDocument); override;
    Destructor Destroy; override;
    Procedure AddObject(AObject : TPDFObject);
    // Commands. These will create objects in the objects list of the page.
    Procedure SetFont(AFontIndex : Integer; AFontSize : TPDFFloat; const
      ASimulateBold: Boolean = False; const ASimulateItalic: Boolean = False); virtual;
    // used for stroking and nonstroking colors - purpose determined by the AStroke parameter
    Procedure SetColor(AColor : TARGBColor; AStroke : Boolean = True); virtual;
    Procedure SetPenStyle(AStyle : TPDFPenStyle; const ALineWidth: TPDFFloat = 1.0); virtual;
    procedure SetPenStyle(ADashArray: TDashArray; const ALineWidth: TPDFFloat = 1.0);
    procedure SetLineCapStyle(AStyle: TPDFLineCapStyle); virtual;
    procedure SetLineJoinStyle(AStyle: TPDFLineJoinStyle); virtual;
    procedure SetMiterLimit(AMiterLimit: TPDFFloat); virtual;
    // Set color and pen style from line style
    Procedure SetLineStyle(AIndex : Integer; AStroke : Boolean = True); overload;
    Procedure SetLineStyle(S : TPDFLineStyleDef; AStroke : Boolean = True); overload;
    { output coordinate is the font baseline. }
    Procedure WriteText(X, Y: TPDFFloat; AText : UTF8String; const ADegrees: single = 0.0; const AUnderline: boolean = false; const AStrikethrough: boolean = false); overload;
    Procedure WriteText(APos: TPDFCoord; AText : UTF8String; const ADegrees: single = 0.0; const AUnderline: boolean = false; const AStrikethrough: boolean = false); overload;
    procedure DrawLine(X1, Y1, X2, Y2, ALineWidth : TPDFFloat; const AStroke: Boolean = True); overload;
    procedure DrawLine(APos1, APos2: TPDFCoord; ALineWidth: TPDFFloat; const AStroke: Boolean = True); overload;
    Procedure DrawLineStyle(X1, Y1, X2, Y2: TPDFFloat; AStyle: Integer); overload;
    Procedure DrawLineStyle(APos1, APos2: TPDFCoord; AStyle: Integer); overload;
    { X, Y coordinates are the bottom-left coordinate of the rectangle. The W and H parameters are in the UnitOfMeasure units. }
    Procedure DrawRect(const X, Y, W, H, ALineWidth: TPDFFloat; const AFill, AStroke : Boolean; const ADegrees: single = 0.0); overload;
    Procedure DrawRect(const APos: TPDFCoord; const W, H, ALineWidth: TPDFFloat; const AFill, AStroke : Boolean; const ADegrees: single = 0.0); overload;
    { X, Y coordinates are the bottom-left coordinate of the rectangle. The W and H parameters are in the UnitOfMeasure units. }
    procedure DrawRoundedRect(const X, Y, W, H, ARadius, ALineWidth: TPDFFloat; const AFill, AStroke : Boolean; const ADegrees: single = 0.0);
    { X, Y coordinates are the bottom-left coordinate of the image. AWidth and AHeight are in image pixels. }
    Procedure DrawImageRawSize(const X, Y: TPDFFloat; const APixelWidth, APixelHeight, ANumber: integer; const ADegrees: single = 0.0); overload;
    Procedure DrawImageRawSize(const APos: TPDFCoord; const APixelWidth, APixelHeight, ANumber: integer; const ADegrees: single = 0.0); overload;
    { X, Y coordinates are the bottom-left coordinate of the image. AWidth and AHeight are in UnitOfMeasure units. }
    Procedure DrawImage(const X, Y: TPDFFloat; const AWidth, AHeight: TPDFFloat; const ANumber: integer; const ADegrees: single = 0.0); overload;
    Procedure DrawImage(const APos: TPDFCoord; const AWidth, AHeight: TPDFFloat; const ANumber: integer; const ADegrees: single = 0.0); overload;
    { X, Y coordinates are the bottom-left coordinate of the boundry rectangle.
      The W and H parameters are in the UnitOfMeasure units. A negative AWidth will
      cause the ellipse to draw to the left of the origin point. }
    Procedure DrawEllipse(const APosX, APosY, AWidth, AHeight, ALineWidth: TPDFFloat; const AFill: Boolean = True; AStroke: Boolean = True; const ADegrees: single = 0.0); overload;
    Procedure DrawEllipse(const APos: TPDFCoord; const AWidth, AHeight, ALineWidth: TPDFFloat; const AFill: Boolean = True; AStroke: Boolean = True; const ADegrees: single = 0.0); overload;
    procedure DrawPolygon(const APoints: array of TPDFCoord; const ALineWidth: TPDFFloat);
    procedure DrawPolyLine(const APoints: array of TPDFCoord; const ALineWidth: TPDFFloat);
    { start a new subpath }
    procedure ResetPath;
    procedure ClipPath;
    { Close the current subpath by appending a straight line segment from the current point to the starting point of the subpath. }
    procedure ClosePath;
    procedure ClosePathStroke;
    { render the actual path }
    procedure StrokePath;
    { Fill using the nonzero winding number rule. }
    procedure FillStrokePath;
    { Fill using the Even-Odd rule. }
    procedure FillEvenOddStrokePath;
    { Graphic stack management }
    procedure PushGraphicsStack;
    procedure PopGraphicsStack;
    { Move the current drawing position to (x, y) }
    procedure MoveTo(x, y: TPDFFloat); overload;
    procedure MoveTo(APos: TPDFCoord); overload;
    { Append a straight segment to the current path, from the current position to (x, y), which becomes the current position. }
    procedure LineTo(x, y: TPDFFloat); overload;
    procedure LineTo(APos: TPDFCoord); overload;
    { Draws an image of the document under the current transformation,
      which maps the unit square onto it. }
    procedure DrawImageXObject(const ANumber: Integer);
    { Append a cubic Bezier curve to the current path
      - The curve extends from the current point to the point (xTo, yTo),
        using (xCtrl1, yCtrl1) and (xCtrl2, yCtrl2) as the Bezier control points
      - The new current point is (xTo, yTo) }
    procedure CubicCurveTo(const xCtrl1, yCtrl1, xCtrl2, yCtrl2, xTo, yTo, ALineWidth: TPDFFloat; AStroke: Boolean = True); overload;
    procedure CubicCurveTo(ACtrl1, ACtrl2, ATo: TPDFCoord; const ALineWidth: TPDFFloat; AStroke: Boolean = True); overload;
    { Append a cubic Bezier curve to the current path
      - The curve extends from the current point to the point (xTo, yTo),
        using the current point and (xCtrl2, yCtrl2) as the Bezier control points
      - The new current point is (xTo, yTo) }
    procedure CubicCurveToV(xCtrl2, yCtrl2, xTo, yTo: TPDFFloat; const ALineWidth: TPDFFloat; AStroke: Boolean = True); overload;
    procedure CubicCurveToV(ACtrl2, ATo: TPDFCoord; const ALineWidth: TPDFFloat; AStroke: Boolean = True); overload;
    { Append a cubic Bezier curve to the current path
      - The curve extends from the current point to the point (xTo, yTo),
        using (xCtrl1, yCtrl1) and (xTo, yTo) as the Bezier control points
      - The new current point is (xTo, yTo) }
    procedure CubicCurveToY(xCtrl1, yCtrl1, xTo, yTo: TPDFFloat; const ALineWidth: TPDFFloat; AStroke: Boolean = True); overload;
    procedure CubicCurveToY(ACtrl1, ATo: TPDFCoord; const ALineWidth: TPDFFloat; AStroke: Boolean = True); overload;
    { Multiplies the current transformation by this matrix. Everything drawn afterwards, until the graphics stack is popped, is affected by it. }
    procedure ConcatMatrix(const A, B, C, D, E, F: TPDFFloat); overload;
    procedure ConcatMatrix(const AMatrix: TPDFTransformMatrix); overload;
    { Fill using the nonzero winding number rule, without stroking. }
    procedure FillPath;
    { Fill using the even-odd rule, without stroking. }
    procedure FillEvenOddPath;
    { Intersects the clip with the current path, using the even-odd rule. }
    procedure ClipPathEvenOdd;
    { Sets the width of the pen without changing anything else. }
    procedure SetLineWidth(const AWidth: TPDFFloat);
    { Sets the dash pattern of the pen and where in the pattern it starts. An empty pattern draws a solid line. }
    procedure SetDashPattern(const APattern: TDashArray; const APhase: TPDFFloat);
    { Puts a graphics state of the document into effect: its alpha, its blend mode and its soft mask. }
    procedure SetGraphicsState(const AIndex: Integer);
    { Paints a shading of the document over the area (bounded by the clip area) }
    procedure PaintShading(const AIndex: Integer);
    { Draws a form of the document, under the current transformation. }
    procedure DrawForm(const AIndex: Integer);
    { Takes a pattern of the document as the colour to fill or stroke with. }
    procedure SetPatternFill(const AIndex: Integer);
    procedure SetPatternStroke(const AIndex: Integer);
    { Writes content stream operators as-is }
    procedure WriteRawContent(const AContent: String);
    { Define a rectangle that becomes a clickable hotspot, referencing the URI argument. }
    Procedure AddExternalLink(const APosX, APosY, AWidth, AHeight: TPDFFloat; const AURI: string; ABorder: boolean = false);
    { Define a rectangle that becomes a clickable hotspot, referencing the document page.
      Uses the corrected destination (jumps to the top of the target page on every viewer). }
    Procedure AddInternalLink(const APosX, APosY, AWidth, AHeight: TPDFFloat; const APageIndex: Integer; ABorder: boolean = false); overload;
    { Same as above, but lets the caller pick the destination mode explicitly.
      Pass gdmLegacy to reproduce the exact pre-fix behaviour for backward compatibility. }
    Procedure AddInternalLink(const APosX, APosY, AWidth, AHeight: TPDFFloat; const APageIndex: Integer; const ADestMode: TPDFGoToDestMode; ABorder: boolean = false); overload;
    { AcroForm fields: create an empty annotation with Annots.AddAnnot, set up its
      Field, then draw it once with one of these methods. AName is mandatory.
      Coordinates work like AddExternalLink. An annotation that is never drawn
      is not written to the PDF. }
    { Uses Field.Value, Alignment, MaxLen, Multiline, ReadOnly, Required, SetFont, Style. }
    Procedure DrawTextField(const AAnnot: TPDFAnnot; const APosX, APosY, AWidth, AHeight: TPDFFloat;
      const AName: String);
    { Uses Field.Checked, ReadOnly, Required, Style. }
    Procedure DrawCheckBoxField(const AAnnot: TPDFAnnot; const APosX, APosY, AWidth, AHeight: TPDFFloat;
      const AName: String);
    { Uses Field.Options, Value, Editable, Alignment, ReadOnly, Required, SetFont, Style. }
    Procedure DrawComboBoxField(const AAnnot: TPDFAnnot; const APosX, APosY, AWidth, AHeight: TPDFFloat;
      const AName: String);
    { Uses Field.Options, Value (or Values with MultiSelect), Alignment, ReadOnly, Required, SetFont, Style. }
    Procedure DrawListBoxField(const AAnnot: TPDFAnnot; const APosX, APosY, AWidth, AHeight: TPDFFloat;
      const AName: String);
    { Radio group: one button per Field.Options string (its export value), Field.Value
      is the selected one. The first button is at APosX/APosY, the next ones follow at
      ADeltaX/ADeltaY steps. Labels are not drawn. Uses ReadOnly, Required and Style too. }
    Procedure DrawRadioField(const AAnnot: TPDFAnnot; const APosX, APosY, AWidth, AHeight: TPDFFloat;
      const AName: String; const ADeltaX, ADeltaY: TPDFFloat);
    { This returns the paper height, converted to whatever UnitOfMeasure is set too }
    function GetPaperHeight: TPDFFloat;
    Function HasImages : Boolean;
    // Quick settings for Paper.
    Property PaperType : TPDFPaperType Read FPaperType Write SetPaperType default ptA4;
    Property Orientation : TPDFPaperOrientation Read FOrientation Write SetOrientation;
    // Set this if you want custom paper size. Setting this will set PaperType to ptCustom.
    Property Paper : TPDFPaper Read FPaper Write SetPaper;
    // Unit of Measure - how the PDF Page should convert the coordinates and dimensions
    property UnitOfMeasure: TPDFUnitOfMeasure read FUnitOfMeasure write SetUnitOfMeasure default uomMillimeters;
    Property ObjectCount: Integer Read GetObjectCount;
    Property Objects[AIndex : Integer] : TPDFObject Read GetO; default;
    // returns the last font object created by SetFont()
    property LastFont: TPDFEmbeddedFont read FLastFont;
    { A 3x3 matrix used to translate the PDF Cartesian coordinate system to an Image coordinate system. }
    property Matrix: TPDFMatrix read FMatrix write FMatrix;
    property Annots: TPDFAnnotList read FAnnots;
  end;


  TPDFPageClass = class of TPDFPage;


  { TPDFSection }

  TPDFSection = Class(TCollectionItem)
  private
    FTitle: String;
    FPages : TFPList; // not owned
    FPageTitles: TStringList; // optional per-page bookmark titles
    function GetP(AIndex : Integer): TPDFPage;
    function GetP: Integer;
    function GetPageTitle(AIndex: Integer): string;
  Public
    Destructor Destroy; override;
    Procedure AddPage(APage : TPDFPage);
    Procedure SetPageTitle(AIndex: Integer; const ATitle: string);
    Property Title : String Read FTitle Write FTitle;
    Property Pages[AIndex : Integer] : TPDFPage Read GetP;
    Property PageCount : Integer Read GetP;
    Property PageTitles[AIndex: Integer]: string read GetPageTitle;
  end;


  { TPDFSectionList }

  TPDFSectionList = Class(TCollection)
  private
    function GetS(AIndex : Integer): TPDFSection;
  Public
    Function AddSection : TPDFSection;
    Property Section[AIndex : Integer] : TPDFSection Read GetS; Default;
  end;


  { TPDFFont }

  TPDFFont = class(TCollectionItem)
  private
    FIsStdFont: boolean;
    FName: String;
    FFontFilename: String;
    FFontStream: TMemoryStream;
    FTrueTypeFile: TTFFileInfo;
    { stores mapping of Char IDs to font Glyph IDs }
    FTextMappingList: TTextMappingList;
    FSubsetFont: TStream;
    procedure   PrepareTextMapping(aStream: TStream = nil);
    procedure   SetFontFilename(const AValue: string);
    procedure   GenerateSubsetFont;
  public
    constructor Create(ACollection: TCollection); override;
    destructor  Destroy; override;
    { Returns a string where each character is replaced with a glyph index value instead. }
    function    GetGlyphIndices(const AText: UnicodeString): AnsiString;
    procedure   AddTextToMappingList(const AText: UnicodeString);
    procedure   LoadFromStream(aStream: TStream);
    Property    FontFile: string read FFontFilename write SetFontFilename;
    Property    FontStream: TMemoryStream read FFontStream;
    Property    Name: String Read FName Write FName;
    property    TextMapping: TTextMappingList read FTextMappingList;
    property    IsStdFont: boolean read FIsStdFont write FIsStdFont;
    property    SubsetFont: TStream read FSubsetFont;
  end;


  { TPDFTrueTypeCharWidths }

  TPDFTrueTypeCharWidths = class(TPDFDocumentObject)
  private
    FEmbeddedFontNum: integer;
    FFontIndex: integer;
  protected
    procedure Write(const AStream: TStream);override;
  public
    constructor Create(const ADocument: TPDFDocument; const AEmbeddedFontNum: integer); overload;
    property EmbeddedFontNum: integer read FEmbeddedFontNum;
    property FontIndex: integer read FFontIndex write FFontIndex;
  end;


  { TPDFFontDefs }

  TPDFFontDefs = Class(TCollection)
  private
    function GetF(AIndex : Integer): TPDFFont;
  Public
    Function FindFont(const AName:string):integer;
    Function AddFontDef : TPDFFont;
    Property FontDefs[AIndex : Integer] : TPDFFont Read GetF; Default;
  end;


  TPDFPages = Class(TPDFDocumentObject)
  private
    FList: TFPObjectList;
    FPageClass: TPDFPageClass;
    function    GetP(AIndex: Integer): TPDFPage;
    function    GetPageCount: integer;
  public
    constructor Create(const ADocument: TPDFDocument); override; overload;
    destructor  Destroy; override;
    function    AddPage: TPDFPage;
    procedure   Add(APage: TPDFPage);
    property    Count: integer read GetPageCount;
    property    Pages[AIndex: Integer]: TPDFPage read GetP; default;
    property    PageClass: TPDFPageClass read FPageClass write FPageClass;
  end;


  { A form XObject:
    Content that is written once and drawn as a unit, with its own coordinate box.
    A form with Group set is a transparency group, which is what an isolated layer and the source of a soft mask are.
    Draw into it with the methods of its page (it is a page all by itself), and place it on a page with TPDFPage.DrawForm.
  }
  TPDFForm = class(TPDFPage)
  private
    FBBox: TPDFDimensions;
    FFormMatrix: TPDFTransformMatrix;
    FGroup: Boolean;
    FIsolated: Boolean;
    FKnockout: Boolean;
    FIndex: Integer;
    FXRef: Integer;
  protected
    procedure AdjustMatrix; override;
  public
    constructor Create(const ADocument: TPDFDocument); override;
    // The box the content of the form covers, in its own coordinates.
    property BBox: TPDFDimensions read FBBox write FBBox;
    // Maps the content of the form into the space it is drawn in.
    property FormMatrix: TPDFTransformMatrix read FFormMatrix write FFormMatrix;
    // True when the form is a transparency group.
    property Group: Boolean read FGroup write FGroup;
    // True when the group starts from a transparent backdrop of its own.
    property Isolated: Boolean read FIsolated write FIsolated;
    // True when each object of the group hides the ones before it.
    property Knockout: Boolean read FKnockout write FKnockout;
    // The number the form is drawn by, as /Fm<number>.
    property Index: Integer read FIndex;
  end;


  { One entry of the /ExtGState resource:
    the alpha, the blend mode and the soft mask that TPDFPage.SetGraphicsState sets. }
  TPDFGraphicsStateItem = class(TCollectionItem)
  private
    FFillAlpha: TPDFFloat;
    FStrokeAlpha: TPDFFloat;
    FBlendMode: TPDFBlendMode;
    FSoftMask: TPDFSoftMaskKind;
    FSoftMaskForm: Integer;
    FXRef: Integer;
  public
    constructor Create(ACollection: TCollection); override;
    // Alpha of everything filled; a negative value leaves it unchanged.
    property FillAlpha: TPDFFloat read FFillAlpha write FFillAlpha;
    // Alpha of everything stroked; a negative value leaves it unchanged.
    property StrokeAlpha: TPDFFloat read FStrokeAlpha write FStrokeAlpha;
    // How a drawing is combined with what lies under it.
    property BlendMode: TPDFBlendMode read FBlendMode write FBlendMode;
    // What the mask reads from its form.
    property SoftMask: TPDFSoftMaskKind read FSoftMask write FSoftMask;
    // The form the soft mask reads, as an index into Forms; -1 for none.
    property SoftMaskForm: Integer read FSoftMaskForm write FSoftMaskForm;
  end;


  { The graphics states of a document, written as its /ExtGState resource. }
  TPDFGraphicsStates = class(TCollection)
  private
    function GetS(AIndex: Integer): TPDFGraphicsStateItem;
  public
    // Appends an empty state.
    function AddState: TPDFGraphicsStateItem;
    property States[AIndex: Integer]: TPDFGraphicsStateItem read GetS; default;
  end;


  { A shading:
    the geometry it runs along (axial or radial) and the colours it runs through. }
  TPDFShadingItem = class(TCollectionItem)
  private
    FKind: TPDFShadingKind;
    FCoords: array[0..5] of TPDFFloat;
    FStops: TPDFShadingStopArray;
    FExtendStart: Boolean;
    FExtendEnd: Boolean;
    FGray: Boolean;
    FXRef: Integer;
    function GetCoord(AIndex: Integer): TPDFFloat;
    procedure SetCoord(AIndex: Integer; AValue: TPDFFloat);
  public
    constructor Create(ACollection: TCollection); override;
    // Appends a colour at a place on the axis. Offsets rise from 0 to 1.
    procedure AddStop(AOffset: TPDFFloat; AColor: TARGBColor);
    // An axis or a pair of circles.
    property Kind: TPDFShadingKind read FKind write FKind;
    { The geometry: x0 y0 x1 y1 for an axis, x0 y0 r0 x1 y1 r1 for circles. }
    property Coords[AIndex: Integer]: TPDFFloat read GetCoord write SetCoord;
    // True when the first colour also paints everything before the axis.
    property ExtendStart: Boolean read FExtendStart write FExtendStart;
    // True when the last colour also paints everything past the axis.
    property ExtendEnd: Boolean read FExtendEnd write FExtendEnd;
    // True for a shading in grey, which a soft mask reads.
    property Gray: Boolean read FGray write FGray;
    // The colours, in the order they were added.
    property Stops: TPDFShadingStopArray read FStops;
  end;


  { The shadings of a document, written as its /Shading resource. }
  TPDFShadings = class(TCollection)
  private
    function GetS(AIndex: Integer): TPDFShadingItem;
  public
    // Appends a shading without colours.
    function AddShading: TPDFShadingItem;
    property Shadings[AIndex: Integer]: TPDFShadingItem read GetS; default;
  end;


  { A pattern that fills with a shading, or with a form repeated over a grid.
    Use it with TPDFPage.SetPatternFill to set the fill or stroke colour. }
  TPDFPatternItem = class(TCollectionItem)
  private
    FShading: Integer;
    FForm: Integer;
    FMatrix: TPDFTransformMatrix;
    FXStep: TPDFFloat;
    FYStep: TPDFFloat;
    FXRef: Integer;
  public
    constructor Create(ACollection: TCollection); override;
    // The shading the pattern paints, as an index into Shadings; -1 for none.
    property Shading: Integer read FShading write FShading;
    // The form the pattern repeats, as an index into Forms; -1 for none.
    property Form: Integer read FForm write FForm;
    // Maps the space of the pattern into the space of the page.
    property Matrix: TPDFTransformMatrix read FMatrix write FMatrix;
    // Distance between two tiles of a form pattern.
    property XStep: TPDFFloat read FXStep write FXStep;
    property YStep: TPDFFloat read FYStep write FYStep;
  end;


  { The patterns of a document, written as its /Pattern resource. }
  TPDFPatterns = class(TCollection)
  private
    function GetP(AIndex: Integer): TPDFPatternItem;
  public
    // Appends a pattern that paints nothing yet.
    function AddPattern: TPDFPatternItem;
    property Patterns[AIndex: Integer]: TPDFPatternItem read GetP; default;
  end;


  { akEmpty: not drawn yet, not written to the PDF. akLink: link.
    akWidget*: AcroForm form fields. }
  TPDFAnnotKind = (akEmpty, akLink, akWidgetText, akWidgetCheckBox, akWidgetRadio,
    akWidgetCombo, akWidgetListBox);

  { Border of a form field, see TPDFAcroFieldStyle.Border. }
  TPDFAcroBorder = class
  private
    FColor: TARGBColor;
    FColorSet: Boolean;
    FSize: TPDFFloat;
    FStyle: TPDFAcroBorderStyle;
    procedure SetColor(AValue: TARGBColor);
  public
    constructor Create;
    { clPDFNone = no border. When not set: no border, black for radio buttons. }
    property Color: TARGBColor read FColor write SetColor;
    // Width in points, 0 = no border.
    property Size: TPDFFloat read FSize write FSize;
    property Style: TPDFAcroBorderStyle read FStyle write FStyle;
  end;

  { Visual style of an AcroForm field, see TPDFAcroField.Style.
    Known issue: some viewers (Chrome/PDFium) alter the colors while a field
    has focus or is being edited. }
  TPDFAcroFieldStyle = class
  private
    FColor: TARGBColor;
    FBackColor: TARGBColor;
    FBackColorSet: Boolean;
    FBorder: TPDFAcroBorder;
    procedure SetBackColor(AValue: TARGBColor);
  public
    constructor Create;
    destructor Destroy; override;
    { Text color; for check boxes and radio buttons the color of the mark.
      clPDFNone (default): the page's text color when the field is drawn for text and
      combo box fields, the viewer's default for the marks. }
    property Color: TARGBColor read FColor write FColor;
    { clPDFNone = transparent. When not set: transparent, white for radio buttons. }
    property BackColor: TARGBColor read FBackColor write SetBackColor;
    property Border: TPDFAcroBorder read FBorder;
  end;

  { AcroForm field properties, see TPDFAnnot.Field. }
  TPDFAcroField = class
  private
    FName: String;
    FValue: String;
    FExportValue: String;
    FChecked: Boolean;
    FOptions: TStrings;
    FValues: TStrings;
    FMaxLen: Integer;
    FReadOnly: Boolean;
    FRequired: Boolean;
    FMultiline: Boolean;
    FEditable: Boolean;
    FMultiSelect: Boolean;
    FAlignment: TPDFAcroTextAlignment;
    FFontIndex: Integer;          // as given to SetFont, -1 = LastFont
    FFontSize: TPDFFloat;         // as given to SetFont, -1 = LastFont
    FBold: Boolean;               // as given to SetFont
    FItalic: Boolean;             // as given to SetFont
    // font written in /DA, resolved when drawn
    FDAFamily: TPDFAcroFontFamily;
    FDABold: Boolean;
    FDAItalic: Boolean;
    FDASize: TPDFFloat;           // 0 = the viewer picks the size
    FDAColor: TARGBColor;
    FRadioIndex: Integer;         // radio groups: selected option, -1 = none, resolved when drawn
    FListIndexes: array of Integer; // list boxes: selected options in ascending order, resolved when drawn
    FStyle: TPDFAcroFieldStyle;
    FObjNum: Integer;             // filled in when written
    procedure SetOptions(AValue: TStrings);
    procedure SetValues(AValue: TStrings);
  public
    constructor Create;
    destructor Destroy; override;
    { Font of text and combo box fields. AFontIndex: index as returned by
      TPDFDocument.AddFont; AFontSize: points, 0 = the viewer picks the size.
      Negative values (the default,
      also when SetFont is not called) mean the font/size of the page's LastFont
      when the field is drawn. ABold/AItalic add a style to the font's own.
      Only Helvetica, Courier and Times are supported; any other font falls
      back to Helvetica. }
    procedure SetFont(const AFontIndex: Integer = -1; const AFontSize: TPDFFloat = -1;
      const ABold: Boolean = False; const AItalic: Boolean = False);
    { Field name (/T), given to Draw*Field. Must be unique in the document. }
    property Name: String read FName;
    // Initial value of text and combo box fields; selected option of a radio group or list box.
    property Value: String read FValue write FValue;
    { "On" state name of check boxes. Not used yet: 'Yes' is always written. }
    property ExportValue: String read FExportValue write FExportValue;
    // Initial state of check boxes.
    property Checked: Boolean read FChecked write FChecked;
    // Combo and list box items or radio group export values, copied on assignment.
    property Options: TStrings read FOptions write SetOptions;
    // Selected options of a list box with MultiSelect (Value is used otherwise), copied on assignment.
    property Values: TStrings read FValues write SetValues;
    // 0 = unlimited. Text fields only.
    property MaxLen: Integer read FMaxLen write FMaxLen;
    property ReadOnly: Boolean read FReadOnly write FReadOnly;
    property Required: Boolean read FRequired write FRequired;
    // Text fields only.
    property Multiline: Boolean read FMultiline write FMultiline;
    // The user can type a value that is not in Options. Combo boxes only.
    property Editable: Boolean read FEditable write FEditable;
    // More than one option can be selected. List boxes only.
    property MultiSelect: Boolean read FMultiSelect write FMultiSelect;
    // Text, combo and list box fields.
    property Alignment: TPDFAcroTextAlignment read FAlignment write FAlignment;
    // The values given to SetFont.
    property FontIndex: Integer read FFontIndex;
    property FontSize: TPDFFloat read FFontSize;
    property Bold: Boolean read FBold;
    property Italic: Boolean read FItalic;
    property Style: TPDFAcroFieldStyle read FStyle;
    // Filled in when the document is written.
    property ObjNum: Integer read FObjNum;
  end;

  TPDFAnnot = class(TPDFObject)
  private
    FLeft: TPDFFloat;
    FBottom: TPDFFloat;
    FWidth: TPDFFloat;
    FHeight: TPDFFloat;
    FURI: string;
    FBorder: boolean;
    FExternalLink: Boolean;
    FDestPageIndex: Integer;
    FDestMode: TPDFGoToDestMode;
    FKind: TPDFAnnotKind;
    FField: TPDFAcroField;        // created on first use
    FRadioDX, FRadioDY: TPDFFloat; // radio groups: offset between buttons
    function GetField: TPDFAcroField;
  public
    constructor Create(const ADocument: TPDFDocument); override; overload;
    constructor Create(const ADocument: TPDFDocument; const ALeft, ABottom, AWidth, AHeight: TPDFFloat; const AURI: String; const ABorder: Boolean = false;
      const AExternalLink: Boolean = true); overload;
    destructor Destroy; override;
    { akEmpty until drawn, see TPDFPage.DrawTextField. }
    property Kind: TPDFAnnotKind read FKind;
    { AcroForm properties: set them before drawing. }
    property Field: TPDFAcroField read GetField;
  end;


  TPDFAnnotList = class(TPDFDocumentObject)
  private
    FList: TFPObjectList;
    procedure   CheckList;
    function    GetAnnot(AIndex: integer): TPDFAnnot;
  public
    destructor  Destroy; override;
    { Appends an empty annotation (akEmpty), written only once drawn. }
    function    AddAnnot: TPDFAnnot;
    function    Count: integer;
    procedure   Add(AAnnot: TPDFAnnot);
    function    IndexOf(AAnnot: TPDFAnnot): integer;
    property    Annots[AIndex: integer]: TPDFAnnot read GetAnnot; default;
  end;


  TPDFImageCompression = (icNone, icDeflate, icJPEG);
  TPDFImageStreamOption = (isoCompressed,isoTransparent);
  TPDFImageStreamOptions = set of TPDFImageStreamOption;

  TPDFColorSpace = (
    csDeviceCMYK, //Device-dependent names
    csDeviceGray,
    csDeviceN,
    csDeviceRGB,
    csCalGray,     //Device-independent names
    csCalRGB,
    csLab,
    csICCBased,
    csIndexed,     //Special names
    csPattern,
    csSeparation);

  { TPDFImageItem }

  TPDFImageItem = Class(TCollectionItem)
  private
    FImage: TFPCustomImage;
    FOwnsImage: Boolean;
    FStreamed: TBytes;
    FCompression: TPDFImageCompression;
    FStreamedMask: TBytes;
    FCompressionMask: TPDFImageCompression;
    FWidth,FHeight : Integer;
    FBitsPerComponent: Integer;
    FColorSpace: TPDFColorSpace;
    FInterpolate: Boolean;

    function GetHasMask: Boolean;
    function GetHeight: Integer;
    function GetStreamed: TBytes;
    function GetStreamedMask: TBytes;
    function GetWidth: Integer;
    procedure SetImage(AValue: TFPCustomImage);
    procedure SetStreamed(AValue: TBytes);
  Protected
    Function WriteStream(const AStreamedData: TBytes; AStream: TStream): int64; virtual;
  Public
    constructor Create(ACollection: TCollection); override;
    Destructor Destroy; override;
    Procedure CreateStreamedData(AUseCompression: Boolean); overload;
    Procedure CreateStreamedData(aOptions : TPDFImageStreamOptions); overload;
    Procedure DetachImage;
    { Takes raw pixels:
      - three bytes of red, green and blue per pixel,
      - row by row from the top,
      - and an alpha plane of one byte per pixel or nothing.
      The data is compressed when the document asks for  compressed images. }
    Procedure SetRawImage(AWidth, AHeight: Integer; const ARGB: TBytes;  const AAlpha: TBytes);
    procedure SetStreamedMask(const AValue: TBytes; const ACompression: TPDFImageCompression);
    Function WriteImageStream(AStream: TStream): int64;
    Function WriteMaskStream(AStream: TStream): int64;
    function Equals(AImage: TFPCustomImage): boolean; reintroduce;

    Property Image : TFPCustomImage Read FImage Write SetImage;
    Property StreamedData : TBytes Read GetStreamed Write SetStreamed;
    Property StreamedMask : TBytes Read GetStreamedMask;
    Property OwnsImage : Boolean Read FOwnsImage Write FOwnsImage;
    Property Width : Integer Read GetWidth;
    Property Height : Integer Read GetHeight;
    Property HasMask : Boolean read GetHasMask;
    property ColorSpace: TPDFColorSpace read FColorSpace write FColorSpace;
    property BitsPerComponent: Integer read FBitsPerComponent write FBitsPerComponent;
    // True when a viewer smooths the image as it scales it.
    property Interpolate: Boolean read FInterpolate write FInterpolate;
  end;


  TPDFImages = Class(TCollection)
  Private
    FOwner: TPDFDocument;
    function GetI(AIndex : Integer): TPDFImageItem;
  Protected
    function GetOwner: TPersistent; override;
  Public
    Constructor Create(AOwner: TPDFDocument; AItemClass : TCollectionItemClass);
    Function AddImageItem : TPDFImageItem;
    { Adds an image from the pixels themselves (See SetRawImage for the format).
      Returns the number the image is drawn by. }
    Function AddRawImage(AWidth, AHeight : Integer; const ARGB : TBytes;
      const AAlpha : TBytes): Integer;
    Function AddJPEGStream(Const AStream : TStream; Width,Height : Integer): Integer;
    Function AddFromStream(Const AStream : TStream; Handler : TFPCustomImageReaderClass;
      KeepImage : Boolean = False): Integer;
    Function AddFromFile(Const AFileName : String; KeepImage : Boolean = False): Integer;
    Property Images[AIndex : Integer] : TPDFImageItem Read GetI; default;
    Property Owner: TPDFDocument read FOwner;
  end;

  TXMPStream = class(TPDFDocumentObject)
    procedure Write(const AStream: TStream); override;
  end;

  TPDFFontNumBaseObject = class(TPDFDocumentObject)
  protected
    FFontNum: integer;
  public
    constructor Create(const ADocument: TPDFDocument; const AFontNum: integer); overload;
    property FontNum: integer read FFontNum;
  end;


  TPDFToUnicode = class(TPDFFontNumBaseObject)
  protected
    procedure Write(const AStream: TStream); override;
  end;


  TCIDToGIDMap = class(TPDFFontNumBaseObject)
  protected
    procedure Write(const AStream: TStream); override;
  end;


  TPDFCIDSet = class(TPDFFontNumBaseObject)
  protected
    procedure Write(const AStream: TStream); override;
  end;


  TPDFLineStyleDef = Class(TCollectionItem)
  private
    FColor: TARGBColor;
    FLineWidth: TPDFFloat;
    FPenStyle: TPDFPenStyle;
    FDashArray: TDashArray;
  Public
    Procedure Assign(Source : TPersistent); override;
  Published
    Property LineWidth : TPDFFloat Read FLineWidth Write FLineWidth;
    Property Color : TARGBColor Read FColor Write FColor Default clBlack;
    Property PenStyle : TPDFPenStyle Read FPenStyle Write FPenStyle Default ppsSolid;
    property DashArray : TDashArray read FDashArray write FDashArray;
  end;


  TPDFLineStyleDefs = Class(TCollection)
  private
    function GetI(AIndex : Integer): TPDFLineStyleDef;
  Public
    Function AddLineStyleDef : TPDFLineStyleDef;
    Property Defs[AIndex : Integer] : TPDFLineStyleDef Read GetI; Default;
  end;

  TPDFOutlineItems = class;

  { TPDFOutlineItem }

  TPDFOutlineItem = class(TCollectionItem)
  private
    FExpanded: Boolean;
    FItems: TPDFOutlineItems;
    FPageIndex: Integer;
    FTitle: String;
    FTop: TPDFFloat;
  public
    constructor Create(ACollection: TCollection); override;
    destructor Destroy; override;
    // Text of the entry, UTF-8 encoded
    property Title: String read FTitle write FTitle;
    // Index of the target page in the pages of the document
    property PageIndex: Integer read FPageIndex write FPageIndex;
    // Distance of the target from the top of the page, in the unit of measure of the page; negative for the top of the page
    property Top: TPDFFloat read FTop write FTop;
    // Show the child entries when the document is opened
    property Expanded: Boolean read FExpanded write FExpanded;
    // Child entries
    property Items: TPDFOutlineItems read FItems;
  end;

  { TPDFOutlineItems }

  TPDFOutlineItems = class(TCollection)
  private
    function GetI(AIndex: Integer): TPDFOutlineItem;
  public
    // Add an entry with title ATitle, pointing to page APageIndex at ATop
    function AddItem(const ATitle: String; APageIndex: Integer; ATop: TPDFFloat = -1): TPDFOutlineItem;
    // Entries of the list
    property Items[AIndex: Integer]: TPDFOutlineItem read GetI; default;
  end;

  { TPDFDocument }

  TPDFDocument = class(TComponent)
  private
    FCatalogue: integer;
    FCurrentColor: string;
    FCurrentWidth: string;
    FLineCapStyle: TPDFLineCapStyle;
    FDefaultOrientation: TPDFPaperOrientation;
    FDefaultPaperType: TPDFPaperType;
    FFontDirectory: string;
    FFontFiles: TStrings;
    FFonts: TPDFFontDefs;
    FImages: TPDFImages;
    FInfos: TPDFInfos;
    FLineStyleDefs: TPDFLineStyleDefs;
    FObjectCount: Integer;
    FOptions: TPDFOptions;
    FPages: TPDFPages;
    FPreferences: Boolean;
    FPageLayout: TPDFPageLayout;
    FSections: TPDFSectionList;
    FTrailer: TPDFDictionary;
    FZoomValue: string;
    FGlobalXRefs: TFPObjectList; // list of TPDFXRef
    FGraphicsStates: TPDFGraphicsStates;
    FShadings: TPDFShadings;
    FPatterns: TPDFPatterns;
    FForms: TFPObjectList; // list of TPDFForm
    FUnitOfMeasure: TPDFUnitOfMeasure;
    FPageXRefs: array of Integer; // maps page index (document reading order) -> xref object number of that page
    FPendingDestArrays: array of TPDFArray;   // GoTo destination arrays awaiting page resolution
    FPendingDestPageIdx: array of Integer;    // target page index for each pending array, same order
    FAcroFormXRef: Integer;                   // /AcroForm dict, 0 until the first field is written
    // fonts in AcroForm /DR [family, bold, italic], 0 until created
    FAcroFormFontXRef: array[TPDFAcroFontFamily, Boolean, Boolean] of Integer;
    FAcroFormZaDbXRef: Integer;               // ZapfDingbats in AcroForm /DR, 0 until created
    FOutlines: TPDFOutlineItems;
    function GetForm(AIndex: Integer): TPDFForm;
    function GetFormCount: Integer;
    function GetX(AIndex : Integer): TPDFXRef;
    function GetXC: Integer;
    function GetTotalAnnotsCount: integer;
    function GetFontNamePrefix(const AFontNum: Integer): string;
    procedure SetFontFiles(AValue: TStrings);
    procedure SetFonts(AValue: TPDFFontDefs);
    procedure SetInfos(AValue: TPDFInfos);
    procedure SetLineStyles(AValue: TPDFLineStyleDefs);
    Procedure SetOptions(aValue : TPDFOptions);
    procedure RecordPageXRef(const APageIndex, AXRefNum: Integer);
    function PageXRefOf(const APageIndex: Integer): Integer;
    procedure AddPendingGoToDest(const AArr: TPDFArray; const APageIndex: Integer);
    procedure ResolvePendingGoToDestinations;
  protected
    // Create all kinds of things, virtual so they can be overridden to create descendents instead
    function CreatePDFPages: TPDFPages; virtual;
    function CreateLineStyles: TPDFLineStyleDefs; virtual;
    function CreateFontDefs: TPDFFontDefs; virtual;
    function CreatePDFImages: TPDFImages; virtual;
    function CreatePDFInfos: TPDFInfos; virtual;
    function CreateSectionList: TPDFSectionList; virtual;
    // Returns next prevoutline
    function CreateSectionOutLine(Const SectionIndex,OutLineRoot,ParentOutLine,NextSect,PrevSect : Integer): Integer; virtual;
    Function CreateSectionsOutLine : Integer; virtual;
    Function CreateSectionPageOutLine(Const S: TPDFSection; Const PageOutLine, PageIndex, NewPage,  ParentOutline, NextOutline, PrevOutLine : Integer) : Integer;virtual;
    procedure AddFontNameToPages(const AName: String; ANum : Integer);
    procedure WriteXRefTable(const AStream: TStream);
    procedure WriteObject(const AObject: integer; const AStream: TStream);
    procedure CreateRefTable;virtual;
    procedure CreateTrailer;virtual;
    procedure CreateFontEntries; virtual;
    procedure CreateImageEntries; virtual;
    procedure CreateAnnotEntries(const APageNum: integer; const APageDict: TPDFDictionary); virtual;
    function CreateContentsEntry(const APageNum: integer): integer;virtual;
    function CreateCatalogEntry: integer;virtual;
    procedure CreateInfoEntry(UseUTF16 : Boolean);virtual;
    procedure CreateMetadataEntry;virtual;
    procedure CreateTrailerID;virtual;
    procedure CreatePreferencesEntry;virtual;
    function CreatePagesEntry(Parent: integer): integer;virtual;
    function CreatePageEntry(Parent, PageNum: integer): integer;virtual;
    function CreateOutlines: integer;virtual;
    function CreateOutlineEntry(Parent, SectNo, PageNo: integer; const ATitle: string): integer;virtual;
    // Writes AItems below the outline object AParent; returns the number of entries visible when AParent is open
    function CreateOutlineItems(AParent: integer; AItems: TPDFOutlineItems): integer; virtual;
    function LoadFont(AFont: TPDFFont): boolean;
    procedure CreateStdFont(const EmbeddedFontName: string; EmbeddedFontNum: integer);virtual;
    procedure CreateTTFFont(const EmbeddedFontNum: integer);virtual;
    procedure CreateTTFDescendantFont(const EmbeddedFontNum: integer);virtual;
    procedure CreateTTFCIDSystemInfo;virtual;
    procedure CreateTp1Font(const EmbeddedFontNum: integer);virtual;
    procedure CreateFontDescriptor(const EmbeddedFontNum: integer);virtual;
    procedure CreateToUnicode(const AFontNum: integer);virtual;
    procedure CreateFontFileEntry(const AFontNum: integer);virtual;
    procedure CreateCIDSet(const AFontNum: integer); virtual;
    procedure CreateImageEntry(ImgWidth, ImgHeight, NumImg: integer;
      out ImageDict: TPDFDictionary);virtual;
    procedure CreateImageMaskEntry(ImgWidth, ImgHeight, NumImg: integer;
      ImageDict: TPDFDictionary);virtual;
    function CreateAnnotEntry(const APageNum, AnnotNum: integer): integer; virtual;
    { Creates the /AcroForm dictionary on first call, returns its object number. }
    function EnsureAcroForm: integer; virtual;
    { Creates a standard font on first use in /AcroForm /DR, returns its resource name (for /DA). }
    function EnsureAcroFormFont(const AFamily: TPDFAcroFontFamily; const ABold, AItalic: Boolean): String; virtual;
    { Creates ZapfDingbats on first use in /AcroForm /DR, returns its resource name (for the /DA of marks). }
    function EnsureAcroFormZaDb: String; virtual;
    { Writes /MK and /BS (border, background) of a form field widget. }
    procedure AddAcroFieldStyle(const ADict: TPDFDictionary; const AField: TPDFAcroField;
      const AKind: TPDFAnnotKind); virtual;
    { Writes /AP /N with the state names only (null values, no streams). }
    procedure AddAcroStateNames(const ADict: TPDFDictionary; const AOnState: String); virtual;
    { Writes the widget of a form-field annotation and adds it to /AcroForm /Fields. }
    function CreateFormFieldEntry(const APageNum, AnnotNum: integer): integer; virtual;
    { Writes a radio group (parent field + one widget per option); returns the first widget. }
    function CreateRadioFieldEntry(const APageNum, AnnotNum: integer): integer; virtual;
    function CreateCIDToGIDMap(const AFontNum: integer): integer; virtual;
    procedure CreatePageStream(APage : TPDFPage; PageNum: integer);
    // The resource dictionary of the first page, or nil when there is none.
    function PageResources: TPDFDictionary;
    procedure CreateShadingEntry(AItem: TPDFShadingItem); virtual;
    procedure CreatePatternEntry(AItem: TPDFPatternItem); virtual;
    procedure CreateGraphicsStateEntry(AItem: TPDFGraphicsStateItem); virtual;
    procedure CreateFormEntry(AForm: TPDFForm); virtual;
    // Writes the graphics states, shadings, patterns and forms, and adds them to the resources of every page and form that may use them.
    procedure CreateExtendedResources; virtual;
    // Adds the named resources of the document to a resource dictionary.
    // The form with the number AExcludeForm is left out, so that a form
    // does not name itself; -1 leaves out none of them.
    procedure AddExtendedResourcesTo(AResources: TPDFDictionary;
      AExcludeForm: Integer); virtual;
    Function CreateString(Const AValue : String) : TPDFString;
    Function CreateUTF16String(Const AValue : UnicodeString; const AFontIndex: integer) : TPDFUTF16String;
    Function CreateUTF8String(Const AValue : UTF8String; const AFontIndex: integer) : TPDFUTF8String;
    Function CreateGlobalXRef: TPDFXRef;
    Function AddGlobalXRef(AXRef : TPDFXRef) : Integer;
    function IndexOfGlobalXRef(const AValue: string): integer;
    Function FindGlobalXRef(Const AName : String) : TPDFXRef;
    Function GlobalXRefByName(Const AName : String) : TPDFXRef;
    Property GlobalXRefs[AIndex : Integer] : TPDFXRef Read GetX;
    Property GlobalXRefCount : Integer Read GetXC;
    Property CurrentColor: string Read FCurrentColor Write FCurrentColor;
    Property CurrentWidth: string Read FCurrentWidth Write FCurrentWidth;
  public
    constructor Create(AOwner : TComponent); override;
    destructor Destroy; override;
    procedure StartDocument;
    procedure Reset;
    procedure SaveToStream(const AStream: TStream); virtual;
    Procedure SaveToFile(Const AFileName : String);
    function  IsStandardPDFFont(AFontName: string): boolean;
    // Returns the widths of the WinAnsi characters of the standard font AFontName, in 1/2048 em.
    function GetStdFontCharWidthsArray(const AFontName: string): TPDFFontWidthArray;
    // Create objects, owned by this document.
    Function CreateEmbeddedFont(const APage: TPDFPage; AFontIndex : Integer; AFontSize : TPDFFloat;
      const ASimulateBold: Boolean = False; const ASimulateItalic: Boolean = False) : TPDFEmbeddedFont;
    Function CreateText(X,Y : TPDFFloat; AText : AnsiString; const AFont: TPDFEmbeddedFont; const ADegrees: single; const AUnderline: boolean; const AStrikethrough: boolean) : TPDFText; overload;
    Function CreateText(X,Y : TPDFFloat; AText : UTF8String; const AFont: TPDFEmbeddedFont; const ADegrees: single; const AUnderline: boolean; const AStrikethrough: boolean) : TPDFUTF8Text; overload;
    Function CreateText(X,Y : TPDFFloat; AText : UnicodeString; const AFont: TPDFEmbeddedFont; const ADegrees: single; const AUnderline: boolean; const AStrikethrough: boolean) : TPDFUTF16Text; overload;
    Function CreateRectangle(const X,Y,W,H, ALineWidth: TPDFFloat; const AFill, AStroke: Boolean) : TPDFRectangle;
    function CreateRoundedRectangle(const X, Y, W, H, ARadius, ALineWidth: TPDFFloat; const AFill, AStroke: Boolean): TPDFRoundedRectangle;
    Function CreateColor(AColor : TARGBColor; AStroke : Boolean) : TPDFColor;
    Function CreateBoolean(AValue : Boolean) : TPDFBoolean;
    Function CreateInteger(AValue : Integer) : TPDFInteger;
    function CreateFloat(AValue: TPDFFloat): TPDFFloatObject;
    Function CreateReference(AValue : Integer) : TPDFReference;
    Function CreateLineStyle(APenStyle: TPDFPenStyle; const ALineWidth: TPDFFloat) : TPDFLineStyle;
    function CreateLineStyle(ADashArray: TDashArray; const ALineWidth: TPDFFloat): TPDFLineStyle;
    function CreateLineCapStyle(ALineCapStyle: TPDFLineCapStyle): TPDFCapStyle;
    function CreateLineJoinStyle(ALineJoinStyle: TPDFLineJoinStyle): TPDFJoinStyle;
    function CreateMiterLimit(AMiterLimit: TPDFFloat): TPDFMiterLimit;
    Function CreateName(AValue : String; const AMustEscape: boolean = True) : TPDFName;
    Function CreateStream(OwnsObjects : Boolean = True) : TPDFStream;
    Function CreateDictionary : TPDFDictionary;
    Function CreateXRef : TPDFXRef;
    Function CreateArray : TPDFArray;
    Function CreateImage(const ALeft, ABottom, AWidth, AHeight: TPDFFloat; ANumber: integer) : TPDFImage;
    { Adds a graphics state, or returns the one already added with the same values.
      A negative alpha leaves that alpha as it is.
      ASoftMaskForm is an index into Forms, and is used only when ASoftMask is not psmNone. }
    Function AddGraphicsState(AFillAlpha, AStrokeAlpha: TPDFFloat;
      ABlendMode: TPDFBlendMode = pbmNormal;
      ASoftMask: TPDFSoftMaskKind = psmNone;
      ASoftMaskForm: Integer = -1) : Integer;
    { Adds a shading running along the axis from (X0,Y0) to (X1,Y1). AGray writes it in grey, which is what a soft mask reads. }
    Function AddAxialShading(X0, Y0, X1, Y1: TPDFFloat;
      const AStops: array of TPDFShadingStop;
      AExtendStart: Boolean = True; AExtendEnd: Boolean = True;
      AGray: Boolean = False) : Integer;
    { Adds a shading running between two circles, the first of which is the focus of an SVG radial gradient. }
    Function AddRadialShading(X0, Y0, R0, X1, Y1, R1: TPDFFloat;
      const AStops: array of TPDFShadingStop;
      AExtendStart: Boolean = True; AExtendEnd: Boolean = True;
      AGray: Boolean = False) : Integer;
    { Adds a pattern painting a shading. It is placed onto the page using a matrix that maps the space the shading was given in. }
    Function AddShadingPattern(AShading: Integer;
      const AMatrix: TPDFTransformMatrix) : Integer;
    { Adds a pattern repeating a form over a grid of AXStep by AYStep. }
    Function AddTilingPattern(AForm: Integer; AXStep, AYStep: TPDFFloat;
      const AMatrix: TPDFTransformMatrix) : Integer;
    { Adds a form covering the given box. Draw into it with its own page methods, and place it with TPDFPage.DrawForm. }
    Function AddForm(const ABBox: TPDFDimensions) : TPDFForm;
    Function AddFont(AName : String) : Integer; overload;
    Function AddFont(AFontFile: String; AName : String) : Integer; overload;
    Function AddFont(AFontStream: TStream; AName : String) : Integer; overload;
    Function AddLineStyleDef(ALineWidth : TPDFFloat; AColor : TARGBColor = clBlack; APenStyle : TPDFPenStyle = ppsSolid) : Integer;
    function AddLineStyleDef(ALineWidth : TPDFFloat; AColor : TARGBColor = clBlack; ADashArray : TDashArray = []) : Integer;
    procedure AddOutputIntent(const Subtype, OutputConditionIdentifier, Info: string; ICCProfile: TStream);
    procedure AddPDFA1sRGBOutputIntent;virtual;
    Property Fonts : TPDFFontDefs Read FFonts Write SetFonts;
    Property Pages : TPDFPages Read FPages;
    Property Images : TPDFImages Read FImages;
    // The graphics states, written as the /ExtGState resource.
    Property GraphicsStates : TPDFGraphicsStates Read FGraphicsStates;
    // The shadings, written as the /Shading resource.
    Property Shadings : TPDFShadings Read FShadings;
    // The patterns, written as the /Pattern resource.
    Property Patterns : TPDFPatterns Read FPatterns;
    // The forms, written as /Fm<index> in the /XObject resource.
    Property Forms[AIndex : Integer] : TPDFForm Read GetForm;
    Property FormCount : Integer Read GetFormCount;
    Function ImageStreamOptions : TPDFImageStreamOptions;
    Property Catalogue: integer Read FCatalogue;
    Property Trailer: TPDFDictionary Read FTrailer;
    Property FontFiles : TStrings Read FFontFiles Write SetFontFiles;
    Property FontDirectory: string Read FFontDirectory Write FFontDirectory;
    Property Sections : TPDFSectionList Read FSections;
    // Document outline; when not empty, it replaces the outline of sections and pages of poOutline
    Property Outlines : TPDFOutlineItems Read FOutlines;
    Property ObjectCount : Integer Read FObjectCount;
    Property LineCapStyle: TPDFLineCapStyle Read FLineCapStyle Write FLineCapStyle;
  Published
    Property Options : TPDFOptions Read FOptions Write SetOptions;
    Property LineStyles : TPDFLineStyleDefs Read FLineStyleDefs Write SetLineStyles;
    property PageLayout: TPDFPageLayout read FPageLayout write FPageLayout default lSingle;
    Property Infos : TPDFInfos Read FInfos Write SetInfos;
    Property DefaultPaperType : TPDFPaperTYpe Read FDefaultPaperType Write FDefaultPaperType;
    Property DefaultOrientation : TPDFPaperOrientation Read FDefaultOrientation Write FDefaultOrientation;
    property DefaultUnitOfMeasure: TPDFUnitOfMeasure read FUnitOfMeasure write FUnitOfMeasure default uomMillimeters;

  end;


const
  CRLF = #13#10;
  PDF_VERSION = '%PDF-1.3';
  PDF_BINARY_BLOB = '%'#$C3#$A4#$C3#$BC#$C3#$B6#$C3#$9F;
  PDF_FILE_END = '%%EOF';
  PDF_MAX_GEN_NUM = 65535;
  PDF_UNICODE_HEADER = 'FEFF001B%s001B';
  PDF_LANG_STRING = 'en';
  PDF_NUMBER_MASK = '0.####';

  { Info from http://www.papersizes.org/a-sizes-all-units.htm }
  PDFPaperSizes : Array[TPDFPaperType,0..1] of Integer = (
    // Height,Width (units in pixels (or Points))
      (0,0),          // ptCustom
      (842,595),      // ptA4
      (595,420),      // ptA5
      (792,612),      // ptLetter
      (1008,612),     // ptLegal
      (756,522),      // ptExecutive
      (684,297),      // ptComm10
      (540,279),      // ptMonarch
      (624,312),      // ptDL
      (649,459),      // ptC5
      (709,499)       // ptB5
    );

  PDFPaperPrintables : Array[TPDFPaperType,0..3] of Integer = (
     // Top,Left,Right,Bottom (units in pixels)
      (0,0,0,0),          // ptCustom
      (10,11,586,822),    // ptA4
      (10,11,407,588),    // ptA5
      (13,13,599,780),    // ptLetter
      (13,13,599,996),    // ptLegal
      (14,13,508,744),    // ptExecutive
      (13,13,284,672),    // ptComm10
      (13,13,266,528),    // ptMonarch
      (14,13,297,611),    // ptDL
      (13,13,446,637),    // ptC5
      (14,13,485,696)     // ptB5
    );

  PageLayoutNames : Array[TPDFPageLayout] of String
                  = ('SinglePage','TwoColumnLeft','OneColumn');


// Helper procedures - made them global for unit testing purposes
procedure CompressStream(AFrom: TStream; ATo: TStream; ACompressLevel: TCompressionLevel = clDefault; ASkipHeader: boolean = False);
procedure CompressString(const AFrom: rawbytestring; var ATo: rawbytestring);
procedure DecompressStream(AFrom: TStream; ATo: TStream);

function mmToPDF(mm: single): TPDFFloat;
function PDFTomm(APixels : TPDFFloat) : Single;
function cmToPDF(cm: single): TPDFFloat;
function PDFtoCM(APixels: TPDFFloat): single;
function InchesToPDF(Inches: single): TPDFFloat;
function PDFtoInches(APixels: TPDFFloat): single;
function FontUnitsTomm(AUnits, APointSize: TPDFFloat; AUnitsPerEm: Integer): single;

function PDFCoord(x, y: TPDFFloat): TPDFCoord;

Operator = (a,b : TPDFDimensions) z : boolean;
Operator = (a,b : TPDFPaper) z : boolean;



implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Math,
  System.Hash.Md5,
  FpPdf.Ttf;
{$ELSE FPC_DOTTEDUNITS}
uses
  math,
  md5,
  fpttf;
{$ENDIF FPC_DOTTEDUNITS}


resourcestring
  rsErrReportFontFileMissing = 'Font File "%s" does not exist.';
  rsErrDictElementNotFound = 'Error: Dictionary element "%s" not found.';
  rsErrInvalidSectionPage = 'Error: Invalid section page index.';
  rsErrNoGlobalDict = 'Error: no global XRef named "%s".';
  rsErrInvalidPageIndex = 'Invalid page index: %d';
  rsErrInvalidAnnotIndex = 'Invalid annot index: %d';
  rsErrNoFontDefined = 'No Font was set - please use SetFont() first.';
  rsErrNoImageReader = 'Unsupported image format - no image reader available.';
  rsErrUnknownStdFont = 'Unknown standard PDF font name <%s>.';
  rsErrInvalidShadingCoord = 'Invalid shading coordinate index: %d';
  rsErrInvalidFormIndex = 'Invalid form index: %d';
  rsErrAnnotNotOnPage = 'The annotation does not belong to this page.';
  rsErrAnnotAlreadyDrawn = 'The annotation has already been drawn.';
  rsErrFieldNameRequired = 'A form field needs a name.';
  rsErrRadioNoOptions = 'A radio group needs at least one option.';
  rsErrRadioValueNotInOptions = 'The radio group value is not one of its options.';
  rsErrListNoOptions = 'A list box needs at least one option.';
  rsErrListValueNotInOptions = 'A list box value is not one of its options.';
  rsErrShortImageData = 'Image data too short: %d bytes needed, %d given.';

{ Includes font metrics constant arrays for the standard PDF fonts. They are
  not used at the moment, but in future we might want to do something with
  them. }
{$I fontmetrics_stdpdf.inc }

type
  // to get access to protected methods
  TTTFFriendClass = class(TTFFileInfo)
  end;

const
  cInchToMM = 25.4;
  cInchToCM = 2.54;
  cDefaultDPI = 72;
  // mm = (pixels * 25.4) / dpi
  // pixels = (mm * dpi) / 25.4
  // cm = ((pixels * 25.4) / dpi) / 10

  // see http://paste.lisp.org/display/1105
  BEZIER: single = 0.5522847498; // = 4/3 * (sqrt(2) - 1);

  PDFColorSpace : array[TPDFColorSpace] of String = (
      'DeviceCMYK', //Device-dependent names
      'DeviceGray',
      'DeviceN',
      'DeviceRGB',
      'CalGray',     //Device-independent names
      'CalRGB',
      'Lab',
      'ICCBased',
      'Indexed',     //Special names
      'Pattern',
      'Separation');

Var
  PDFFormatSettings : TFormatSettings;

Operator = (a,b : TPDFDimensions) z : boolean;

begin
  z:=(a.B=b.b) and (a.T=b.t) and (a.l=b.l) and (a.r=b.r);
end;

Operator = (a,b : TPDFPaper) z : boolean;

begin
  z:=(a.H=b.H) and (a.W=b.W) and (a.Printable=b.Printable);
end;


function GetLocalTZD(ADate: TDateTime; ISO8601: Boolean): string;
var
  i: Integer;
  fmt: string;
begin
  if ISO8601 then
    fmt := '%.2d:%.2d'
  else
    fmt := '%.2d''%.2d''';
  i := GetLocalTimeOffset(ADate, False); //min
  if i < 0 then
    Result := '+'
  else if i = 0 then begin
    Result := 'Z';
    Exit;
  end else
    Result := '-';
  i := Abs(i);
  Result := Result + Format(fmt, [i div 60, i mod 60]);
end;

function DateToPdfDate(const ADate: TDateTime): string;
begin
  Result:=FormatDateTime('"D:"yyyymmddhhnnss', ADate)+GetLocalTZD(ADate, False);
end;

function FormatPDFInt(const Value: integer; PadLen: integer): string;
begin
  Result:=IntToStr(Value);
  Dec(PadLen,Length(Result));
  if PadLen>0 then
    Result:=StringOfChar('0',Padlen)+Result;
end;

procedure CompressStream(AFrom: TStream; ATo: TStream; ACompressLevel: TCompressionLevel = clDefault; ASkipHeader: boolean = False);
var
  c: TCompressionStream;
begin
  if AFrom.Size = 0 then
  begin
    ATo.Size := 0;
    Exit; //==>
  end;

  c := TCompressionStream.Create(ACompressLevel, ATo, ASkipHeader);
  try
    AFrom.Position := 0;
    c.CopyFrom(AFrom, AFrom.Size);
    //c.Flush; called in c.Free
  finally
    c.Free;
  end;
end;

procedure CompressString(const AFrom: rawbytestring; var ATo: rawbytestring);
var
  lStreamFrom : TStringStream;
  lStreamTo  : TStringStream;
begin
  { TODO : Possible improvement would be to perform this compression directly on
           the string as a buffer, and not go through the stream stage. }
  lStreamFrom := TStringStream.Create(AFrom);
  try
    lStreamTo  := TStringStream.Create('');
    try
      lStreamFrom.Position := 0;
      lStreamTo.Size := 0;
      CompressStream(lStreamFrom, lStreamTo);
      ATo  := lStreamTo.DataString;
    finally
      lStreamTo.Free;
    end;
  finally
    lStreamFrom.Free;
  end;
end;

procedure DecompressStream(AFrom: TStream; ATo: TStream);

Const
  BufSize = 1024; // 1K

Type
  TBuffer = Array[0..BufSize-1] of byte;

var
  d: TDecompressionStream;
  Count : Integer;
  Buffer : TBuffer;

begin
  if AFrom.Size = 0 then
  begin
    ATo.Size := 0;
    Exit; //==>
  end;
  FillMem(@Buffer, SizeOf(TBuffer), 0);

  AFrom.Position := 0;
  AFrom.Seek(0,soFromEnd);
  D:=TDecompressionStream.Create(AFrom, False);
  try
    repeat
       Count:=D.Read(Buffer,BufSize);
       ATo.WriteBuffer(Buffer,Count);
     until (Count<BufSize);
  finally
    d.Free;
  end;
end;

function mmToPDF(mm: single): TPDFFloat;
begin
  Result := mm * (cDefaultDPI / cInchToMM);
end;

function PDFTomm(APixels: TPDFFloat): Single;
begin
  Result := (APixels * cInchToMM) / cDefaultDPI;
end;

function cmToPDF(cm: single): TPDFFloat;
begin
  Result := cm *(cDefaultDPI / cInchToCM);
end;

function PDFtoCM(APixels: TPDFFloat): single;
begin
  Result := (APixels * cInchToCM) / cDefaultDPI;
end;

function InchesToPDF(Inches: single): TPDFFloat;
begin
  Result := Inches * cDefaultDPI;
end;

function PDFCoord(x, y: TPDFFloat): TPDFCoord;
begin
  Result.x := x;
  Result.y := y;
end;

function PDFtoInches(APixels: TPDFFloat): single;
begin
  Result := APixels / cDefaultDPI;
end;

function FontUnitsTomm(AUnits, APointSize: TPDFFloat; AUnitsPerEm: Integer): single;
begin
  Result := AUnits * APointSize * gTTFontCache.DPI / (72 * AUnitsPerEm);
  Result := Result * cInchToMM / gTTFontCache.DPI;
end;

function XMLEscape(const Data: string): string;
var
  iPos, i: Integer;

  procedure Encode(const AStr: string);
  begin
    Move(AStr[1], result[iPos], Length(AStr) * SizeOf(Char));
    Inc(iPos, Length(AStr));
  end;

begin
  SetLength(result, Length(Data) * 6);
  iPos := 1;
  for i := 1 to length(Data) do
    case Data[i] of
      '<': Encode('&lt;');
      '>': Encode('&gt;');
      '&': Encode('&amp;');
      '"': Encode('&quot;');
    else
      result[iPos] := Data[i];
      Inc(iPos);
    end;
  SetLength(result, iPos - 1);
end;

{ TPDFMemoryStream }

procedure TPDFMemoryStream.Write(const AStream: TStream);
begin
  FBuffer.Position := 0;
  AStream.CopyFrom(FBuffer, FBuffer.Size);
end;

constructor TPDFMemoryStream.Create(const ADocument: TPDFDocument; AStream: TStream);
begin
  FBuffer := TMemoryStream.Create;
  FBuffer.LoadFromStream(AStream);
end;

destructor TPDFMemoryStream.Destroy;
begin
  FreeAndNil(FBuffer);
  inherited Destroy;
end;

{ TXMPStream }

procedure TXMPStream.Write(const AStream: TStream);

  procedure Add(const Tag, Value: string);
  begin
    WriteString('<', AStream);
    WriteString(Tag, AStream);
    WriteString('>', AStream);
    WriteString(Value, AStream);
    WriteString('</', AStream);
    WriteString(Tag, AStream);
    WriteString('>'+CRLF, AStream);
  end;

  function DateToISO8601Date(t: TDateTime): string;
  begin
    Result := FormatDateTime('yyyy-mm-dd"T"hh:nn:ss', t) + GetLocalTZD(t, True);
  end;

var
  i: integer;
const
    NBSP: UnicodeChar = UnicodeChar($FEFF);
begin
  WriteString('<?xpacket begin="'+UnicodeCharToString(@NBSP)+'" id="W5M0MpCehiHzreSzNTczkc9d"?>'+CRLF, AStream);
  WriteString('<x:xmpmeta xmlns:x="adobe:ns:meta/">'+CRLF, AStream);
  WriteString('<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#">'+CRLF, AStream);

  WriteString('<rdf:Description rdf:about=""', AStream);
  WriteString(' xmlns:pdfaid="http://www.aiim.org/pdfa/ns/id/"', AStream);
  WriteString('>'+CRLF, AStream);
  //PDF/A
  Add('pdfaid:part', '1');
  Add('pdfaid:conformance', 'B');
  WriteString('</rdf:Description>'+CRLF, AStream);

  WriteString('<rdf:Description rdf:about=""', AStream);
  WriteString(' xmlns:pdf="http://ns.adobe.com/pdf/1.3/"', AStream);
  WriteString('>'+CRLF, AStream);
  Add('pdf:Producer', XMLEscape(Document.Infos.Producer));
  if Document.Infos.Keywords <> '' then
    Add('pdf:Keywords', XMLEscape(Document.Infos.Keywords));
  WriteString('</rdf:Description>'+CRLF, AStream);

  WriteString('<rdf:Description rdf:about=""', AStream);
  WriteString(' xmlns:xmp="http://ns.adobe.com/xap/1.0/"', AStream);
  WriteString('>'+CRLF, AStream);
  if Document.Infos.ApplicationName <> '' then
    Add('xmp:CreatorTool', XMLEscape(Document.Infos.ApplicationName));
  if Document.Infos.CreationDate <> 0 then
    Add('xmp:CreateDate', DateToISO8601Date(Document.Infos.CreationDate));
  WriteString('</rdf:Description>'+CRLF, AStream);

  if (Document.Infos.Title <> '') or (Document.Infos.Author <> '') then
  begin
    WriteString('<rdf:Description rdf:about=""', AStream);
    WriteString(' xmlns:dc="http://purl.org/dc/elements/1.1/"', AStream);
    WriteString('>'+CRLF, AStream);

    if Document.Infos.Title <> '' then
      Add('dc:title', '<rdf:Alt><rdf:li xml:lang="x-default">'+XMLEscape(Document.Infos.Title)+'</rdf:li></rdf:Alt>');
    if Document.Infos.Author <> '' then
      Add('dc:creator', '<rdf:Seq><rdf:li>'+ XMLEscape(Document.Infos.Author) + '</rdf:li></rdf:Seq>');
  WriteString('</rdf:Description>'+CRLF, AStream);
  end;

  WriteString('</rdf:RDF>'+CRLF, AStream);
  WriteString('</x:xmpmeta>'+CRLF, AStream);

  //Recommended whitespace padding for inplace editing
  for i := 1 to 21 do
    WriteString('                                                                                                   '+CRLF, AStream);
  WriteString('<?xpacket end="w"?>', AStream);
end;

{ TPDFRawHexString }

procedure TPDFRawHexString.Write(const AStream: TStream);
begin
  WriteString('<'+FValue+'>', AStream);
end;

constructor TPDFRawHexString.Create(const ADocument: TPDFDocument; const AValue: String);
begin
  inherited Create(ADocument);
  FValue := AValue;
end;

{ TPDFMatrix }

function TPDFMatrix.Transform(APoint: TPDFCoord): TPDFCoord;
begin
  Result.x := _00 * APoint.x + _20;
  Result.y := _11 * APoint.y + _21;
end;

function TPDFMatrix.Transform(X, Y: TPDFFloat): TPDFCoord;
begin
  Result.x := _00 * X + _20;
  Result.y := _11 * Y + _21;
end;

function TPDFMatrix.ReverseTransform(APoint: TPDFCoord): TPDFCoord;
begin
  Result.x := (APoint.x - _20) / _00;
  Result.y := (APoint.y - _21) / _11;
end;

procedure TPDFMatrix.SetXScalation(const AValue: TPDFFloat);
begin
  _00 := AValue;
end;

procedure TPDFMatrix.SetYScalation(const AValue: TPDFFloat);
begin
  _11 := AValue;
end;

procedure TPDFMatrix.SetXTranslation(const AValue: TPDFFloat);
begin
  _20 := AValue;
end;

procedure TPDFMatrix.SetYTranslation(const AValue: TPDFFloat);
begin
  _21 := AValue;
end;

{ TPDFFont }

procedure TPDFFont.PrepareTextMapping(aStream: TStream);
begin
  if (FFontFilename = '') and (FFontStream=nil) then
    exit;
  // only create objects when needed
  if FTextMappingList<>nil then
    EPDF.Create('TPDFFont.PrepareTextMapping already created');
  FTextMappingList := TTextMappingList.Create;
  FTrueTypeFile := TTFFileInfo.Create;
  if FFontStream<>nil then
  begin
    FFontStream.Position:=0;
    FTrueTypeFile.LoadFromStream(FFontStream);
  end else
    FTrueTypeFile.LoadFromFile(FFontFilename);
  FTrueTypeFile.PrepareFontDefinition('cp1252', True);
end;

procedure TPDFFont.SetFontFilename(const AValue: string);
begin
  if FFontFilename = AValue then
    Exit;
  FFontFilename := AValue;
  PrepareTextMapping;
end;

procedure TPDFFont.GenerateSubsetFont;
var
  f: TFontSubsetter;
  {$ifdef gdebug}
  fs: TFileStream;
  {$endif}
begin
  if Assigned(FSubsetFont) then
    FreeAndNil(FSubSetFont);
  // CFF (PostScript outline) fonts cannot be subset by the TrueType subsetter.
  // Embed the entire font file instead.
  if FTrueTypeFile.IsCFF then
  begin
    FSubSetFont := TMemoryStream.Create;
    if FFontStream <> nil then
    begin
      FFontStream.Position := 0;
      TMemoryStream(FSubSetFont).CopyFrom(FFontStream, FFontStream.Size);
    end
    else
      TMemoryStream(FSubSetFont).LoadFromFile(FFontFilename);
    FSubSetFont.Position := 0;
    Exit;
  end;
  f := TFontSubsetter.Create(FTrueTypeFile, FTextMappingList);
  try
    FSubSetFont := TMemoryStream.Create;
    f.SaveToStream(FSubsetFont);
    {$ifdef gdebug}
    fs := TFileStream.Create(FTrueTypeFile.PostScriptName + '-subset.ttf', fmCreate);
    FSubSetFont.Position := 0;
    TMemoryStream(FSubsetFont).SaveToStream(fs);
    fs.Free;
    {$endif}
  finally
    f.Free;
  end;
end;

constructor TPDFFont.Create(ACollection: TCollection);
begin
  inherited Create(ACollection);
  FSubsetFont := nil;
end;

destructor TPDFFont.Destroy;
begin
  FreeAndNil(FFontStream);
  FreeAndNil(FTextMappingList);
  FreeAndNil(FTrueTypeFile);
  FreeAndNil(FSubSetFont);
  inherited Destroy;
end;

function TPDFFont.GetGlyphIndices(const AText: UnicodeString): AnsiString;
var
  i: integer;
  c: word;
  n: integer;
begin
  Result := '';
  if Length(AText) = 0 then
    Exit;
  for i := 1 to Length(AText) do
  begin
    c := Word(AText[i]);
    for n := 0 to FTextMappingList.Count-1 do
    begin
      if FTextMappingList[n].CharID = c then
      begin
        result := Result + IntToHex(FTextMappingList[n].GlyphID, 4);
        c:=0;
        break;
      end;
    end;
    if C<>0 then
      Result:=Result+IntToHex(C, 4);
  end;
end;

procedure TPDFFont.AddTextToMappingList(const AText: UnicodeString);
var
  i: integer;
  c: uint16; // Unicode codepoint
  gid: uint16;
begin
  if AText = '' then
    Exit;
  for i := 1 to Length(AText) do
  begin
    c := uint16(AText[i]);
    gid := FTrueTypeFile.GetGlyphIndex(c);
    FTextMappingList.Add(c, gid);
  end;
end;

procedure TPDFFont.LoadFromStream(aStream: TStream);
begin
  if FFontStream=aStream then Exit;
  if FFontStream<>nil then
    raise EPDF.Create('TPDFFont.SetFontStream has already a stream');
  if FFontFilename<>'' then
    raise EPDF.Create('TPDFFont.SetFontStream has already a file');
  FFontStream:=TMemoryStream.Create;
  FFontStream.CopyFrom(aStream,aStream.Size-aStream.Position);
  PrepareTextMapping;
end;

{ TPDFTrueTypeCharWidths }

// TODO: (optional improvement) CID -> Unicode mappings, use ranges to generate a smaller CMap
//       See pdfbox's writeTo() method in ToUnicodeWriter.java
procedure TPDFTrueTypeCharWidths.Write(const AStream: TStream);
var
  i: integer;
  s: string;
  lst: TTextMappingList;
  lFont: TTFFileInfo;
  lWidthIndex: integer;
begin
  s := '';
  lst := Document.Fonts[EmbeddedFontNum].TextMapping;
  lst.Sort;
  lFont := Document.Fonts[EmbeddedFontNum].FTrueTypeFile;

  {$IFDEF gdebug}
  System.WriteLn('****** isFixedPitch = ', BoolToStr(lFont.PostScript.isFixedPitch > 0, True));
  System.WriteLn('****** Head.UnitsPerEm := ', lFont.Head.UnitsPerEm );
  System.WriteLn('****** HHead.numberOfHMetrics := ', lFont.HHead.numberOfHMetrics );
  {$ENDIF}

  { NOTE: Monospaced fonts may not have a width for every glyph
          the last one is for subsequent glyphs.  }
  for i := 0 to lst.Count-1 do
  begin
    if lst[i].GlyphID < lFont.HHead.numberOfHMetrics then
      lWidthIndex := lst[i].GlyphID
    else
      lWidthIndex := lFont.HHead.numberOfHMetrics-1;
    s :=  s + Format(' %d [%d]', [lst[i].GlyphID, TTTFFriendClass(lFont).ToNatural(lFont.Widths[lWidthIndex].AdvanceWidth)])
  end;

  WriteString(s, AStream);
end;

constructor TPDFTrueTypeCharWidths.Create(const ADocument: TPDFDocument; const AEmbeddedFontNum: integer);
begin
  inherited Create(ADocument);
  FEmbeddedFontNum := AEmbeddedFontNum;
end;

{ TPDFMoveTo }

class function TPDFMoveTo.Command(APos: TPDFCoord): String;

begin
  Result:=Command(APos.X,APos.Y);
end;

class function TPDFMoveTo.Command(AX, AY: TPDFFloat): String;
begin
  Result:=FloatStr(AX)+' '+FloatStr(AY)+' m'+CRLF;
end;

procedure TPDFMoveTo.Write(const AStream: TStream);
begin
  WriteString(Command(FPos),AStream);
end;

constructor TPDFMoveTo.Create(const ADocument: TPDFDocument; const AX,
  AY: TPDFFloat);
begin
  Inherited Create(ADocument);
  FPos.X:=AX;
  FPos.Y:=AY;
end;

constructor TPDFMoveTo.Create(const ADocument: TPDFDocument;
  const APos: TPDFCoord);
begin
  Inherited Create(ADocument);
  FPos:=APos;
end;

{ TPDFResetPath }

procedure TPDFResetPath.Write(const AStream: TStream);
begin
  WriteString(Command, AStream);
end;

class function TPDFResetPath.Command: string;
begin
  Result := 'n' + CRLF;
end;

{ TPDFClosePath }

procedure TPDFClosePath.Write(const AStream: TStream);
begin
  WriteString(Command, AStream);
end;

class function TPDFClosePath.Command: string;
begin
  Result := 'h' + CRLF;
end;

{ TPDFStrokePath }

procedure TPDFStrokePath.Write(const AStream: TStream);
begin
  WriteString(Command, AStream);
end;

class function TPDFStrokePath.Command: string;
begin
  Result := 'S' + CRLF;
end;

{ TPDFClipPath }

procedure TPDFClipPath.Write(const AStream: TStream);
begin
  WriteString(Command, AStream);
end;

class function TPDFClipPath.Command: string;
begin
  Result := 'W n' + CRLF;
end;


{ TPDFPushGraphicsStack }

procedure TPDFPushGraphicsStack.Write(const AStream: TStream);
begin
  WriteString(Command, AStream);
end;

class function TPDFPushGraphicsStack.Command: string;
begin
  Result := 'q'+CRLF;
end;

{ TPDFPopGraphicsStack }

procedure TPDFPopGraphicsStack.Write(const AStream: TStream);
begin
  WriteString(Command, AStream);
  // disable cache
  Self.Document.CurrentWidth:='';
  Self.Document.CurrentColor:='';
end;

class function TPDFPopGraphicsStack.Command: string;
begin
  Result := 'Q' + CRLF;
end;

{ TPDFEllipse }

procedure TPDFEllipse.Write(const AStream: TStream);
Var
  X,Y,W2,H2,WS,HS : TPDFFloat;
begin
  if FStroke then
    SetWidth(FLineWidth, AStream);

  X:=FCenter.X;
  Y:=FCenter.Y;
  W2:=FDimensions.X/2;
  H2:=FDimensions.Y/2;
  WS:=W2*BEZIER;
  HS:=H2*BEZIER;
  // Starting point
  WriteString(TPDFMoveTo.Command(X,Y+H2),AStream);
  WriteString(TPDFCurveC.Command(X, Y+H2-HS, X+W2-WS, Y, X+W2, Y),AStream);
  WriteString(TPDFCurveC.Command(X+W2+WS, Y, X+W2*2, Y+H2-HS, X+W2*2, Y+H2),AStream);
  WriteString(TPDFCurveC.Command(X+W2*2, Y+H2+HS, X+W2+WS, Y+H2*2, X+W2, Y+H2*2),AStream);
  WriteString(TPDFCurveC.Command(X+W2-WS, Y+H2*2, X, Y+H2+HS, X, Y+H2),AStream);

  if FStroke and FFill then
    WriteString('b'+CRLF, AStream)
  else if FFill then
    WriteString('f'+CRLF, AStream)
  else if FStroke then
    WriteString('S'+CRLF, AStream);
  (*
  // should we default to this if no stroking or filling is required?
  else
    WriteString('n'+CRLF, AStream); // see PDF 1.3 Specification document on page 152
  *)
end;

constructor TPDFEllipse.Create(const ADocument: TPDFDocument; const APosX, APosY, AWidth, AHeight,
  ALineWidth: TPDFFloat; const AFill: Boolean; AStroke: Boolean);
begin
  Inherited Create(ADocument);
  FLineWidth:=ALineWidth;
  FCenter.X:=APosX;
  FCenter.Y:=APosY;
  FDimensions.X:=AWidth;
  FDimensions.Y:=AHeight;
  FFill:=AFill;
  FStroke:=AStroke;
end;

{ TPDFCurveY }

procedure TPDFCurveY.Write(const AStream: TStream);

begin
  if FStroke then
    SetWidth(FWidth,AStream);
  WriteString(FloatStr(FP1.X)+' '+FloatStr(FP1.Y)+' '+
              FloatStr(FP3.X)+' '+FloatStr(FP3.Y)+' y'+CRLF,AStream);
  if FStroke then
    WriteString('S'+CRLF, AStream);
end;

constructor TPDFCurveY.Create(const ADocument: TPDFDocument; const X1, Y1, X3,
  Y3, AWidth: TPDFFloat; AStroke: Boolean);
begin
  Inherited Create(ADocument);
  FP1.X:=X1;
  FP1.Y:=Y1;
  FP3.X:=X3;
  FP3.Y:=Y3;
  FWidth:=AWidth;
  FStroke:=AStroke;
end;

constructor TPDFCurveY.Create(const ADocument: TPDFDocument; const AP1,
  AP3: TPDFCoord; AWidth: TPDFFloat; AStroke: Boolean);
begin
  Inherited Create(ADocument);
  FP1:=AP1;
  FP3:=AP3;
  FWidth:=AWidth;
  FStroke:=AStroke;
end;


{ TPDFCurveV }

procedure TPDFCurveV.Write(const AStream: TStream);

begin
  if FStroke then
    SetWidth(FWidth,AStream);
  WriteString(FloatStr(FP2.X)+' '+FloatStr(FP2.Y)+' '+
              FloatStr(FP3.X)+' '+FloatStr(FP3.Y)+' v'+CRLF,AStream);
  if FStroke then
    WriteString('S'+CRLF, AStream);
end;

constructor TPDFCurveV.Create(const ADocument: TPDFDocument; const X2, Y2, X3,
  Y3, AWidth: TPDFFloat;AStroke: Boolean = True);
begin
  Inherited Create(ADocument);
  FP2.X:=X2;
  FP2.Y:=Y2;
  FP3.X:=X3;
  FP3.Y:=Y3;
  FWidth:=AWidth;
  FStroke:=AStroke;
end;

constructor TPDFCurveV.Create(const ADocument: TPDFDocument; const AP2,
  AP3: TPDFCoord; AWidth: TPDFFloat;AStroke: Boolean = True);
begin
  Inherited Create(ADocument);
  FP2:=AP2;
  FP3:=AP3;
  FWidth:=AWidth;
  FStroke:=AStroke;
end;

{ TPDFCurveC }

class function TPDFCurveC.Command(const xCtrl1, yCtrl1, xCtrl2, yCtrl2, xTo, yTo: TPDFFloat): String;
begin
  Result:=FloatStr(xCtrl1)+' '+FloatStr(yCtrl1)+' '+
          FloatStr(xCtrl2)+' '+FloatStr(yCtrl2)+' '+
          FloatStr(xTo)+' '+FloatStr(yTo)+' c'+CRLF
end;

class function TPDFCurveC.Command(const ACtrl1, ACtrl2, ATo3: TPDFCoord): String;
begin
  Result := Command(ACtrl1.X, ACtrl1.Y, ACtrl2.X, ACtrl2.Y, ATo3.X, ATo3.Y);
end;

procedure TPDFCurveC.Write(const AStream: TStream);
begin
  if FStroke then
    SetWidth(FWidth, AStream);
  WriteString(Command(FCtrl1, FCtrl2, FTo), AStream);
  if FStroke then
    WriteString('S'+CRLF, AStream);
end;

constructor TPDFCurveC.Create(const ADocument: TPDFDocument; const xCtrl1, yCtrl1, xCtrl2, yCtrl2, xTo, yTo,
  AWidth: TPDFFloat; AStroke: Boolean);
begin
  Inherited Create(ADocument);
  FCtrl1.X := xCtrl1;
  FCtrl1.Y := yCtrl1;
  FCtrl2.X := xCtrl2;
  FCtrl2.Y := yCtrl2;
  FTo.X := xTo;
  FTo.Y := yTo;
  FWidth := AWidth;
  FStroke := AStroke;
end;

constructor TPDFCurveC.Create(const ADocument: TPDFDocument; const ACtrl1, ACtrl2, ATo3: TPDFCoord;
    AWidth: TPDFFloat; AStroke: Boolean);
begin
  Inherited Create(ADocument);
  FCtrl1 := ACtrl1;
  FCtrl2 := ACtrl2;
  FTo := ATo3;
  FWidth := AWidth;
  FStroke := AStroke;
end;

{ TPDFLineStyleDef }

Procedure TPDFLineStyleDef.Assign(Source : TPersistent);

Var
 L : TPDFLineStyleDef;

begin
  if Source is TPDFLineStyleDef then
    begin
    L:=Source as TPDFLineStyleDef;
    LineWidth:=L.LineWidth;
    Color:=L.Color;
    PenStyle:=L.PenStyle;
    DashArray:=L.DashArray;
    end
  else
    Inherited;
end;


{ TPDFLineStyleDefs }

function TPDFLineStyleDefs.GetI(AIndex : Integer): TPDFLineStyleDef;
begin
  Result:=TPDFLineStyleDef(Items[AIndex]);
end;

function TPDFLineStyleDefs.AddLineStyleDef: TPDFLineStyleDef;
begin
  Result:=Add as TPDFLineStyleDef;
end;

{ TPDFOutlineItem }

constructor TPDFOutlineItem.Create(ACollection: TCollection);

begin
  inherited Create(ACollection);
  FItems:=TPDFOutlineItems.Create(TPDFOutlineItem);
  FTop:=-1;
end;


destructor TPDFOutlineItem.Destroy;

begin
  FreeAndNil(FItems);
  inherited Destroy;
end;


{ TPDFOutlineItems }

function TPDFOutlineItems.GetI(AIndex: Integer): TPDFOutlineItem;

begin
  Result:=TPDFOutlineItem(inherited Items[AIndex]);
end;


function TPDFOutlineItems.AddItem(const ATitle: String; APageIndex: Integer; ATop: TPDFFloat): TPDFOutlineItem;

begin
  Result:=Add as TPDFOutlineItem;
  Result.Title:=ATitle;
  Result.PageIndex:=APageIndex;
  Result.Top:=ATop;
end;


// A number with the precision a transformation matrix needs, written
// without a decimal separator of the locale.
function PDFMatrixFloatStr(F: TPDFFloat): String;

var
  I: Integer;

begin
  Str(F:0:6, Result);
  Result := Trim(Result);
  if Pos('.', Result) > 0 then
    begin
    I := Length(Result);
    while (I > 1) and (Result[I] = '0') do
      Dec(I);
    if Result[I] = '.' then
      Dec(I);
    SetLength(Result, I);
    end;
  if Result = '-0' then
    Result := '0';
end;


// The six numbers of a matrix, in the order the cm operator takes them.
function PDFMatrixStr(const AMatrix: TPDFTransformMatrix): String;

begin
  Result := PDFMatrixFloatStr(AMatrix.A) + ' ' + PDFMatrixFloatStr(AMatrix.B)
    + ' ' + PDFMatrixFloatStr(AMatrix.C) + ' ' + PDFMatrixFloatStr(AMatrix.D)
    + ' ' + PDFMatrixFloatStr(AMatrix.E) + ' ' + PDFMatrixFloatStr(AMatrix.F);
end;


{ TPDFForm }

constructor TPDFForm.Create(const ADocument: TPDFDocument);

begin
  inherited Create(ADocument);
  FIndex := -1;
  FXRef := -1;
  FGroup := True;
  FIsolated := True;
  FKnockout := False;
  FillChar(FFormMatrix, SizeOf(FFormMatrix), 0);
  FFormMatrix.A := 1;
  FFormMatrix.D := 1;
  UnitOfMeasure := uomPixels;
  AdjustMatrix;
end;


procedure TPDFForm.AdjustMatrix;

begin
  FMatrix._00 := 1;
  FMatrix._11 := 1;
  FMatrix._20 := 0;
  FMatrix._21 := 0;
end;


{ TPDFGraphicsStateItem }

constructor TPDFGraphicsStateItem.Create(ACollection: TCollection);

begin
  inherited Create(ACollection);
  FFillAlpha := -1;
  FStrokeAlpha := -1;
  FBlendMode := pbmNormal;
  FSoftMask := psmNone;
  FSoftMaskForm := -1;
  FXRef := -1;
end;


{ TPDFGraphicsStates }

function TPDFGraphicsStates.GetS(AIndex: Integer): TPDFGraphicsStateItem;

begin
  Result := TPDFGraphicsStateItem(Items[AIndex]);
end;


function TPDFGraphicsStates.AddState: TPDFGraphicsStateItem;

begin
  Result := TPDFGraphicsStateItem(Add);
end;


{ TPDFShadingItem }

constructor TPDFShadingItem.Create(ACollection: TCollection);

var
  I: Integer;

begin
  inherited Create(ACollection);
  FKind := pshAxial;
  for I := 0 to 5 do
    FCoords[I] := 0;
  FExtendStart := True;
  FExtendEnd := True;
  FGray := False;
  FXRef := -1;
end;


function TPDFShadingItem.GetCoord(AIndex: Integer): TPDFFloat;

begin
  if (AIndex < 0) or (AIndex > 5) then
    raise EPDF.CreateFmt(rsErrInvalidShadingCoord, [AIndex]);
  Result := FCoords[AIndex];
end;


procedure TPDFShadingItem.SetCoord(AIndex: Integer; AValue: TPDFFloat);

begin
  if (AIndex < 0) or (AIndex > 5) then
    raise EPDF.CreateFmt(rsErrInvalidShadingCoord, [AIndex]);
  FCoords[AIndex] := AValue;
end;


procedure TPDFShadingItem.AddStop(AOffset: TPDFFloat; AColor: TARGBColor);

var
  L: Integer;

begin
  L := Length(FStops);
  SetLength(FStops, L + 1);
  FStops[L].Offset := AOffset;
  FStops[L].Color := AColor;
end;


{ TPDFShadings }

function TPDFShadings.GetS(AIndex: Integer): TPDFShadingItem;

begin
  Result := TPDFShadingItem(Items[AIndex]);
end;


function TPDFShadings.AddShading: TPDFShadingItem;

begin
  Result := TPDFShadingItem(Add);
end;


{ TPDFPatternItem }

constructor TPDFPatternItem.Create(ACollection: TCollection);

begin
  inherited Create(ACollection);
  FShading := -1;
  FForm := -1;
  FXStep := 1;
  FYStep := 1;
  FillChar(FMatrix, SizeOf(FMatrix), 0);
  FMatrix.A := 1;
  FMatrix.D := 1;
  FXRef := -1;
end;


{ TPDFPatterns }

function TPDFPatterns.GetP(AIndex: Integer): TPDFPatternItem;

begin
  Result := TPDFPatternItem(Items[AIndex]);
end;


function TPDFPatterns.AddPattern: TPDFPatternItem;

begin
  Result := TPDFPatternItem(Add);
end;


{ TPDFPages }

function TPDFPages.GetP(AIndex : Integer): TPDFPage;
begin
  if Assigned(Flist) then
    Result:=TPDFPage(FList[Aindex])
  else
    Raise EListError.CreateFmt(rsErrInvalidPageIndex,[AIndex]);
end;

function TPDFPages.GetPageCount: integer;
begin
  result := FList.Count;
end;

constructor TPDFPages.Create(const ADocument: TPDFDocument);
begin
  inherited Create(ADocument);
  FPageClass := TPDFPage;
end;

destructor TPDFPages.Destroy;
begin
  FreeAndNil(FList);
  inherited Destroy;
end;

function TPDFPages.AddPage: TPDFPage;
begin
  if (FList=Nil) then
    FList:=TFPObjectList.Create;
  Result := PageClass.Create(Document);
  FList.Add(Result);
end;

procedure TPDFPages.Add(APage: TPDFPage);
begin
  if (FList = nil) then
    FList := TFPObjectList.Create;
  FList.Add(APage);
end;

{ Maps a standard font name to a form-field family/style; anything else gives plain Helvetica. }
procedure StdFontToAcroFont(const AFontName: String; out AFamily: TPDFAcroFontFamily;
  out ABold, AItalic: Boolean);
begin
  AFamily := affHelvetica;
  ABold := False;
  AItalic := False;
  case AFontName of
    'Helvetica':             ;
    'Helvetica-Bold':        ABold := True;
    'Helvetica-Oblique':     AItalic := True;
    'Helvetica-BoldOblique': begin ABold := True; AItalic := True; end;
    'Courier':               AFamily := affCourier;
    'Courier-Bold':          begin AFamily := affCourier; ABold := True; end;
    'Courier-Oblique':       begin AFamily := affCourier; AItalic := True; end;
    'Courier-BoldOblique':   begin AFamily := affCourier; ABold := True; AItalic := True; end;
    'Times-Roman':           AFamily := affTimes;
    'Times-Bold':            begin AFamily := affTimes; ABold := True; end;
    'Times-Italic':          begin AFamily := affTimes; AItalic := True; end;
    'Times-BoldItalic':      begin AFamily := affTimes; ABold := True; AItalic := True; end;
  end;
end;

{ TPDFAcroField }

constructor TPDFAcroBorder.Create;
begin
  inherited Create;
  FColor := clPDFNone;
  FSize := 1;
end;

procedure TPDFAcroBorder.SetColor(AValue: TARGBColor);
begin
  FColor := AValue;
  FColorSet := True;
end;

constructor TPDFAcroFieldStyle.Create;
begin
  inherited Create;
  FColor := clPDFNone;
  FBackColor := clPDFNone;
  FBorder := TPDFAcroBorder.Create;
end;

destructor TPDFAcroFieldStyle.Destroy;
begin
  FreeAndNil(FBorder);
  inherited Destroy;
end;

procedure TPDFAcroFieldStyle.SetBackColor(AValue: TARGBColor);
begin
  FBackColor := AValue;
  FBackColorSet := True;
end;

constructor TPDFAcroField.Create;
begin
  inherited Create;
  FStyle := TPDFAcroFieldStyle.Create;
  FOptions := TStringList.Create;
  FValues := TStringList.Create;
  FRadioIndex := -1;
  FExportValue := 'Yes';
  FFontIndex := -1;
  FFontSize := -1;
end;

destructor TPDFAcroField.Destroy;
begin
  FreeAndNil(FStyle);
  FreeAndNil(FOptions);
  FreeAndNil(FValues);
  inherited Destroy;
end;

procedure TPDFAcroField.SetOptions(AValue: TStrings);
begin
  if AValue = nil then
    FOptions.Clear
  else
    FOptions.Assign(AValue);
end;

procedure TPDFAcroField.SetValues(AValue: TStrings);
begin
  if AValue = nil then
    FValues.Clear
  else
    FValues.Assign(AValue);
end;

procedure TPDFAcroField.SetFont(const AFontIndex: Integer; const AFontSize: TPDFFloat;
  const ABold: Boolean; const AItalic: Boolean);
begin
  FFontIndex := AFontIndex;
  FFontSize := AFontSize;
  FBold := ABold;
  FItalic := AItalic;
end;

{ TPDFAnnot }

constructor TPDFAnnot.Create(const ADocument: TPDFDocument);
begin
  inherited Create(ADocument);
  FKind := akEmpty;
end;

constructor TPDFAnnot.Create(const ADocument: TPDFDocument; const ALeft, ABottom, AWidth, AHeight: TPDFFloat;
  const AURI: String; const ABorder: Boolean; const AExternalLink: Boolean);
begin
  Create(ADocument);
  FKind := akLink;
  FLeft := ALeft;
  FBottom := ABottom;
  FWidth := AWidth;
  FHeight := AHeight;
  FURI := AURI;
  FBorder := ABorder;
  FExternalLink := AExternalLink;
end;

destructor TPDFAnnot.Destroy;
begin
  FreeAndNil(FField);
  inherited Destroy;
end;

function TPDFAnnot.GetField: TPDFAcroField;
begin
  if FField = nil then
    FField := TPDFAcroField.Create;
  Result := FField;
end;

{ TPDFAnnotList }

procedure TPDFAnnotList.CheckList;
begin
  if (FList = nil) then
    FList := TFPObjectList.Create;
end;

function TPDFAnnotList.GetAnnot(AIndex: integer): TPDFAnnot;
begin
  if Assigned(FList) then
    Result := TPDFAnnot(FList[AIndex])
  else
    raise EListError.CreateFmt(rsErrInvalidAnnotIndex, [AIndex]);
end;

destructor TPDFAnnotList.Destroy;
begin
  FreeAndNil(FList);
  inherited Destroy;
end;

function TPDFAnnotList.AddAnnot: TPDFAnnot;
begin
  CheckList;
  Result := TPDFAnnot.Create(Document);
  FList.Add(Result);
end;

function TPDFAnnotList.Count: integer;
begin
  if Assigned(FList) then
    result := FList.Count
  else
    result := 0;
end;

procedure TPDFAnnotList.Add(AAnnot: TPDFAnnot);
begin
  CheckList;
  FList.Add(AAnnot);
end;

function TPDFAnnotList.IndexOf(AAnnot: TPDFAnnot): integer;
begin
  CheckList;
  Result := FList.IndexOf(AAnnot);
end;


{ TPDFPage }

function TPDFPage.GetO(AIndex : Integer): TPDFObject;
begin
  Result:=TPDFObject(FObjects[AIndex]);
end;

function TPDFPage.GetObjectCount: Integer;
begin
  if FObjects=Nil then
    Result:=0
  else
    Result:=FObjects.Count;
end;

function TPDFPage.CreateAnnotList: TPDFAnnotList;
begin
  result := TPDFAnnotList.Create(Document);
end;

procedure TPDFPage.SetOrientation(AValue: TPDFPaperOrientation);
begin
  if FOrientation=AValue then Exit;
  FOrientation:=AValue;
  CalcPaperSize;
  AdjustMatrix;
end;

procedure TPDFPage.SetPaper(AValue: TPDFPaper);
begin
  if FPaper=AValue then exit;
  FPaper:=AValue;
  FPaperType:=ptCustom;
  // No need to call calcpapersize
  AdjustMatrix;
end;

procedure TPDFPage.CalcPaperSize;
var
  PP: TPDFPaper;
  O1, O2: Integer;
begin
  if PaperType = ptCustom then
    Exit;
  O1 := 0;
  O2 := 1;
  if Orientation = ppoLandScape then
  begin
    O1 := 1;
    O2 := 0;
  end;
  PP.H:=PDFPaperSizes[PaperType][O1];
  PP.W:=PDFPaperSizes[PaperType][O2];
  PP.Printable.T:=PDFPaperPrintables[PaperType][O1];
  PP.Printable.L:=PDFPaperPrintables[PaperType][O2];
  PP.Printable.R:=PDFPaperPrintables[PaperType][2+O1];
  PP.Printable.B:=PDFPaperPrintables[PaperType][2+O2];
  Paper:=PP;
end;

procedure TPDFPage.SetPaperType(AValue: TPDFPaperType);
begin
  if FPaperType=AValue then Exit;
  FPaperType:=AValue;
  if FPaperType<>ptCustom then
    CalcPaperSize;
  AdjustMatrix;
end;

procedure TPDFPage.AddTextToLookupLists(AText: UTF8String);
var
  str: UnicodeString;
begin
  if AText = '' then
    Exit;
  str := UTF8Decode(AText);
  Document.Fonts[FLastFont.FontIndex].AddTextToMappingList(str);
end;

procedure TPDFPage.DoUnitConversion(var APoint: TPDFCoord);
begin
  case FUnitOfMeasure of
    uomMillimeters:
      begin
        APoint.X := mmToPDF(APoint.X);
        APoint.Y := mmToPDF(APoint.Y);
      end;
    uomCentimeters:
      begin
        APoint.X := cmToPDF(APoint.X);
        APoint.Y := cmToPDF(APoint.Y);
      end;
    uomInches:
      begin
        APoint.X := InchesToPDF(APoint.X);
        APoint.Y := InchesToPDF(APoint.Y);
      end;
  end;
end;

procedure TPDFPage.CreateStdFontText(X, Y: TPDFFloat; AText: AnsiString; const AFont: TPDFEmbeddedFont;
  const ADegrees: single; const AUnderline: boolean; const AStrikethrough: boolean);
var
  T: TPDFText;
begin
  T := Document.CreateText(X, Y, AText, AFont, ADegrees, AUnderline, AStrikeThrough);
  AddObject(T);
end;

procedure TPDFPage.CreateTTFFontText(X, Y: TPDFFloat; AText: UTF8String; const AFont: TPDFEmbeddedFont;
  const ADegrees: single; const AUnderline: boolean; const AStrikethrough: boolean);
var
  T: TPDFUTF8Text;
begin
  AddTextToLookupLists(AText);
  T := Document.CreateText(X, Y, AText, AFont, ADegrees, AUnderline, AStrikeThrough);
  AddObject(T);
end;

procedure TPDFPage.SetUnitOfMeasure(AValue: TPDFUnitOfMeasure);
begin
  if FUnitOfMeasure = AValue then
    Exit;
  FUnitOfMeasure := AValue;
  AdjustMatrix;
end;

procedure TPDFPage.AdjustMatrix;
begin
  if poPageOriginAtTop in Document.Options then
  begin
    FMatrix._11 := -1;
    FMatrix._21 := GetPaperHeight;
  end
  else
  begin
    FMatrix._11 := 1;
    FMatrix._21 := 0;
  end;
end;

constructor TPDFPage.Create(const ADocument: TPDFDocument);
begin
  inherited Create(ADocument);
  FLastFont := nil;
  FLastFontColor := clBlack;
  If Assigned(ADocument) then
    begin
    PaperType := ADocument.DefaultPaperType;
    Orientation := ADocument.DefaultOrientation;
    FUnitOfMeasure:=ADocument.DefaultUnitOfMeasure;
    end
  else
    begin
    FPaperType:=ptA4;
    CalcPaperSize;
    FUnitOfMeasure := uomMillimeters;
    end;
  FMatrix._00 := 1;
  FMatrix._20 := 0;
  AdjustMatrix;
  FAnnots := CreateAnnotList;
end;

destructor TPDFPage.Destroy;
begin
  FreeAndNil(FObjects);
  FreeAndNil(FAnnots);
  inherited Destroy;
end;

procedure TPDFPage.AddObject(AObject: TPDFObject);
begin
  if FObjects=Nil then
    FObjects:=TObjectList.Create;
  FObjects.Add(AObject);
end;

procedure TPDFPage.SetFont(AFontIndex: Integer; AFontSize: TPDFFloat;
  const ASimulateBold: Boolean; const ASimulateItalic: Boolean);
Var
  F : TPDFEmbeddedFont;
begin
  F:=Document.CreateEmbeddedFont(self, AFontIndex, AFontSize, ASimulateBold, ASimulateItalic);
  AddObject(F);
  FLastFont := F;
end;

procedure TPDFPage.SetColor(AColor: TARGBColor; AStroke : Boolean = True);
Var
  C : TPDFColor;
begin
  C:=Document.CreateColor(AColor,AStroke);
  if not AStroke then
    FLastFontColor := AColor;
  AddObject(C);
end;

procedure TPDFPage.SetPenStyle(AStyle: TPDFPenStyle; const ALineWidth: TPDFFloat);
Var
  L : TPDFLineStyle;
begin
  L:=Document.CreateLineStyle(AStyle, ALineWidth);
  AddObject(L);
end;

procedure TPDFPage.SetPenStyle(ADashArray: TDashArray; const
  ALineWidth: TPDFFloat);
var
  L: TPDFLineStyle;
begin
  L := Document.CreateLineStyle(ADashArray, ALineWidth);
  AddObject(L);
end;

procedure TPDFPage.SetLineCapStyle(AStyle: TPDFLineCapStyle);
var
  C: TPDFCapStyle;
begin
  Document.LineCapStyle := AStyle;
  C := Document.CreateLineCapStyle(AStyle);
  AddObject(C);
end;

procedure TPDFPage.SetLineJoinStyle(AStyle: TPDFLineJoinStyle);
var
  J: TPDFJoinStyle;
begin
  J := Document.CreateLineJoinStyle(AStyle);
  AddObject(J);
end;

procedure TPDFPage.SetMiterLimit(AMiterLimit: TPDFFloat);
var
  M: TPDFMiterLimit;
begin
  M := Document.CreateMiterLimit(AMiterLimit);
  AddObject(M);
end;

procedure TPDFPage.SetLineStyle(AIndex: Integer; AStroke : Boolean = True);
begin
  SetLineStyle(Document.LineStyles[Aindex],AStroke);
end;

procedure TPDFPage.SetLineStyle(S: TPDFLineStyleDef; AStroke: Boolean = True);
begin
  SetColor(S.Color,AStroke);
  if Length(S.DashArray) = 0 then
    SetPenStyle(S.PenStyle, S.LineWidth)
  else
    SetPenStyle(S.DashArray, S.LineWidth);
end;

procedure TPDFPage.WriteText(X, Y: TPDFFloat; AText: UTF8String; const ADegrees: single;
    const AUnderline: boolean; const AStrikethrough: boolean);
var
  p: TPDFCoord;
begin
  if not Assigned(FLastFont) then
    raise EPDF.Create(rsErrNoFontDefined);
  p := Matrix.Transform(X, Y);
  DoUnitConversion(p);
  if Document.Fonts[FLastFont.FontIndex].IsStdFont then
    CreateStdFontText(p.X, p.Y, AText, FLastFont, ADegrees, AUnderline, AStrikeThrough)
  else
    CreateTTFFontText(p.X, p.Y, AText, FLastFont, ADegrees, AUnderline, AStrikeThrough);
end;

procedure TPDFPage.WriteText(APos: TPDFCoord; AText: UTF8String; const ADegrees: single;
    const AUnderline: boolean; const AStrikethrough: boolean);
begin
  WriteText(APos.X, APos.Y, AText, ADegrees, AUnderline, AStrikeThrough);
end;

procedure TPDFPage.DrawLine(X1, Y1, X2, Y2, ALineWidth: TPDFFloat; const AStroke: Boolean = True);
var
  L : TPDFLineSegment;
  p1, p2: TPDFCoord;
begin
  p1 := Matrix.Transform(X1, Y1);
  p2 := Matrix.Transform(X2, Y2);
  DoUnitConversion(p1);
  DoUnitConversion(p2);
  L := TPDFLineSegment.Create(Document, ALineWidth, p1.X, p1.Y, p2.X, p2.Y, AStroke);
  AddObject(L);
end;

procedure TPDFPage.DrawLine(APos1, APos2: TPDFCoord; ALineWidth: TPDFFloat;
  const AStroke: Boolean);
begin
  DrawLine(APos1.X, APos1.Y, APos2.X, APos2.Y, ALineWidth, AStroke);
end;

procedure TPDFPage.DrawLineStyle(X1, Y1, X2, Y2: TPDFFloat; AStyle: Integer);
var
  S: TPDFLineStyleDef;
begin
  S := Document.LineStyles[AStyle];
  SetLineStyle(S);
  DrawLine(X1, Y1, X2, Y2, S.LineWidth);
end;

procedure TPDFPage.DrawLineStyle(APos1, APos2: TPDFCoord; AStyle: Integer);
begin
  DrawLineStyle(APos1.X, APos1.Y, APos2.X, APos2.Y, AStyle);
end;

procedure TPDFPage.DrawRect(const X, Y, W, H, ALineWidth: TPDFFloat; const AFill, AStroke: Boolean;
  const ADegrees: single);
var
  R: TPDFRectangle;
  p1, p2: TPDFCoord;
  t1, t2, t3: string;
  rad, rads,radc: single;
begin
  p1 := Matrix.Transform(X, Y);
  DoUnitConversion(p1);
  p2.X := W;
  p2.Y := H;
  DoUnitConversion(p2);

  if ADegrees <> 0.0 then
  begin
    rad := DegToRad(-ADegrees);
    sincos(rad,rads,radc);
    t1 := FormatFloat(PDF_NUMBER_MASK, radc, PDFFormatSettings);
    t2 := FormatFloat(PDF_NUMBER_MASK, -rads, PDFFormatSettings);
    t3 := FormatFloat(PDF_NUMBER_MASK, rads, PDFFormatSettings);
    AddObject(TPDFPushGraphicsStack.Create(Document));
    // PDF v1.3 page 132 & 143
    AddObject(TPDFFreeFormString.Create(Document, Format('%s %s %s %s %.4f %.4f cm',
      [t1, t2, t3, t1, p1.X, p1.Y], PDFFormatSettings) + CRLF));
    // co-ordinates are now based on the newly transformed matrix co-ordinates.
    R := Document.CreateRectangle(0, 0, p2.X, p2.Y, ALineWidth, AFill, AStroke);
  end
  else
    R := Document.CreateRectangle(p1.X, p1.Y, p2.X, p2.Y, ALineWidth, AFill, AStroke);

  AddObject(R);

  if ADegrees <> 0.0 then
    AddObject(TPDFPopGraphicsStack.Create(Document));
end;

procedure TPDFPage.DrawRect(const APos: TPDFCoord; const W, H, ALineWidth: TPDFFloat; const AFill, AStroke: Boolean;
  const ADegrees: single);
begin
  DrawRect(APos.X, APos.Y, W, H, ALineWidth, AFill, AStroke, ADegrees);
end;

procedure TPDFPage.DrawRoundedRect(const X, Y, W, H, ARadius, ALineWidth: TPDFFloat; const AFill, AStroke: Boolean;
  const ADegrees: single);
var
  R: TPDFRoundedRectangle;
  p1, p2, p3: TPDFCoord;
  t1, t2, t3: string;
  rad, rads, radc: single;
begin
  p1 := Matrix.Transform(X, Y);
  DoUnitConversion(p1);
  p2.X := W;
  p2.Y := H;
  DoUnitConversion(p2);
  p3.X := ARadius;
  p3.Y := 0;
  DoUnitConversion(p3);
  if ADegrees <> 0.0 then
  begin
    rad := DegToRad(-ADegrees);
    sincos(rad,rads,radc);
    t1 := FormatFloat(PDF_NUMBER_MASK, radc, PDFFormatSettings);
    t2 := FormatFloat(PDF_NUMBER_MASK, -rads, PDFFormatSettings);
    t3 := FormatFloat(PDF_NUMBER_MASK, rads, PDFFormatSettings);
    AddObject(TPDFPushGraphicsStack.Create(Document));
    // PDF v1.3 page 132 & 143
    AddObject(TPDFFreeFormString.Create(Document, Format('%s %s %s %s %.4f %.4f cm',
      [t1, t2, t3, t1, p1.X, p1.Y], PDFFormatSettings) + CRLF));
    // co-ordinates are now based on the newly transformed matrix co-ordinates.
    R := Document.CreateRoundedRectangle(0, 0, p2.X, p2.Y, p3.X, ALineWidth, AFill, AStroke);
  end
  else
    R := Document.CreateRoundedRectangle(p1.X, p1.Y, p2.X, p2.Y, p3.X, ALineWidth, AFill, AStroke);

  AddObject(R);

  if ADegrees <> 0.0 then
    AddObject(TPDFPopGraphicsStack.Create(Document));
end;

procedure TPDFPage.DrawImageRawSize(const X, Y: TPDFFloat; const APixelWidth, APixelHeight, ANumber: integer;
  const ADegrees: single);
var
  p1: TPDFCoord;
  t1, t2, t3: string;
  rad, rads,radc: single;
begin
  p1 := Matrix.Transform(X, Y);
  DoUnitConversion(p1);
  if ADegrees <> 0.0 then
  begin
    rad := DegToRad(-ADegrees);
    sincos(rad,rads,radc);
    t1 := FormatFloat(PDF_NUMBER_MASK, radc, PDFFormatSettings);
    t2 := FormatFloat(PDF_NUMBER_MASK, -rads, PDFFormatSettings);
    t3 := FormatFloat(PDF_NUMBER_MASK, rads, PDFFormatSettings);
    AddObject(TPDFPushGraphicsStack.Create(Document));
    // PDF v1.3 page 132 & 143
    AddObject(TPDFFreeFormString.Create(Document, Format('%s %s %s %s %.4f %.4f cm',
      [t1, t2, t3, t1, p1.X, p1.Y], PDFFormatSettings) + CRLF));
    // co-ordinates are now based on the newly transformed matrix co-ordinates.
    AddObject(Document.CreateImage(0, 0, APixelWidth, APixelHeight, ANumber));
  end
  else
    AddObject(Document.CreateImage(p1.X, p1.Y, APixelWidth, APixelHeight, ANumber));

  if ADegrees <> 0.0 then
    AddObject(TPDFPopGraphicsStack.Create(Document));
end;

procedure TPDFPage.DrawImageRawSize(const APos: TPDFCoord; const APixelWidth, APixelHeight, ANumber: integer;
  const ADegrees: single);
begin
  DrawImage(APos.X, APos.Y, APixelWidth, APixelHeight, ANumber, ADegrees);
end;

procedure TPDFPage.DrawImage(const X, Y: TPDFFloat; const AWidth, AHeight: TPDFFloat; const ANumber: integer;
  const ADegrees: single);
var
  p1, p2: TPDFCoord;
  t1, t2, t3: string;
  rad, rads, radc: single;
begin
  p1 := Matrix.Transform(X, Y);
  DoUnitConversion(p1);
  p2.X := AWidth;
  p2.Y := AHeight;
  DoUnitConversion(p2);

  if ADegrees <> 0.0 then
  begin
    rad := DegToRad(-ADegrees);
    sincos(rad,rads,radc);
    t1 := FormatFloat(PDF_NUMBER_MASK, radc, PDFFormatSettings);
    t2 := FormatFloat(PDF_NUMBER_MASK, -rads, PDFFormatSettings);
    t3 := FormatFloat(PDF_NUMBER_MASK, rads, PDFFormatSettings);
    AddObject(TPDFPushGraphicsStack.Create(Document));
    // PDF v1.3 page 132 & 143
    AddObject(TPDFFreeFormString.Create(Document, Format('%s %s %s %s %.4f %.4f cm',
      [t1, t2, t3, t1, p1.X, p1.Y], PDFFormatSettings) + CRLF));
    // co-ordinates are now based on the newly transformed matrix co-ordinates.
    AddObject(Document.CreateImage(0, 0, p2.X, p2.Y, ANumber));
  end
  else
    AddObject(Document.CreateImage(p1.X, p1.Y, p2.X, p2.Y, ANumber));

  if ADegrees <> 0.0 then
    AddObject(TPDFPopGraphicsStack.Create(Document));
end;

procedure TPDFPage.DrawImage(const APos: TPDFCoord; const AWidth, AHeight: TPDFFloat; const ANumber: integer;
  const ADegrees: single);
begin
  DrawImage(APos.X, APos.Y, AWidth, AHeight, ANumber, ADegrees);
end;

procedure TPDFPage.DrawEllipse(const APosX, APosY, AWidth, AHeight, ALineWidth: TPDFFloat; const AFill: Boolean;
  AStroke: Boolean; const ADegrees: single);
var
  p1, p2: TPDFCoord;
  t1, t2, t3: string;
  rad, rads, radc: single;
begin
  p1 := Matrix.Transform(APosX, APosY);
  DoUnitConversion(p1);
  p2.X := AWidth;
  p2.Y := AHeight;
  DoUnitConversion(p2);

  if ADegrees <> 0.0 then
  begin
    rad := DegToRad(-ADegrees);
    sincos(rad, rads, radc);
    t1 := FormatFloat(PDF_NUMBER_MASK, radc, PDFFormatSettings);
    t2 := FormatFloat(PDF_NUMBER_MASK, -rads, PDFFormatSettings);
    t3 := FormatFloat(PDF_NUMBER_MASK, rads, PDFFormatSettings);
    AddObject(TPDFPushGraphicsStack.Create(Document));
    // PDF v1.3 page 132 & 143
    AddObject(TPDFFreeFormString.Create(Document, Format('%s %s %s %s %.4f %.4f cm',
      [t1, t2, t3, t1, p1.X, p1.Y], PDFFormatSettings) + CRLF));
    // co-ordinates are now based on the newly transformed matrix co-ordinates.
    AddObject(TPDFEllipse.Create(Document, 0, 0, p2.X, p2.Y, ALineWidth, AFill, AStroke));
  end
  else
    AddObject(TPDFEllipse.Create(Document, p1.X, p1.Y, p2.X, p2.Y, ALineWidth, AFill, AStroke));

  if ADegrees <> 0.0 then
    AddObject(TPDFPopGraphicsStack.Create(Document));
end;

procedure TPDFPage.DrawEllipse(const APos: TPDFCoord; const AWidth, AHeight, ALineWidth: TPDFFloat;
  const AFill: Boolean; AStroke: Boolean; const ADegrees: single);
begin
  DrawEllipse(APos.X, APos.Y, AWidth, AHeight, ALineWidth, AFill, AStroke, ADegrees);
end;

procedure TPDFPage.DrawPolygon(const APoints: array of TPDFCoord; const ALineWidth: TPDFFloat);
begin
  DrawPolyLine(APoints, ALineWidth);
  ClosePath;
end;

procedure TPDFPage.DrawPolyLine(const APoints: array of TPDFCoord; const ALineWidth: TPDFFloat);
var
  i: integer;
begin
  if Length(APoints) < 2 then
    Exit; { not enough points to draw a line. Should this raise an exception? }
  MoveTo(APoints[0].X, APoints[0].Y);
  for i := Low(APoints)+1 to High(APoints) do
    DrawLine(APoints[i-1].X, APoints[i-1].Y, APoints[i].X, APoints[i].Y, ALineWidth, False);
end;

procedure TPDFPage.ResetPath;
begin
  AddObject(TPDFResetPath.Create(Document));
end;

procedure TPDFPage.ClipPath;
begin
  AddObject(TPDFClipPath.Create(Document));
end;


procedure TPDFPage.ClosePath;
begin
  AddObject(TPDFClosePath.Create(Document));
end;

procedure TPDFPage.ClosePathStroke;
begin
  AddObject(TPDFFreeFormString.Create(Document, 's'+CRLF));
end;

procedure TPDFPage.StrokePath;
begin
  AddObject(TPDFStrokePath.Create(Document));
end;

procedure TPDFPage.FillStrokePath;
begin
  AddObject(TPDFFreeFormString.Create(Document, 'B'+CRLF));
end;

procedure TPDFPage.FillEvenOddStrokePath;
begin
  AddObject(TPDFFreeFormString.Create(Document, 'B*'+CRLF));
end;

procedure TPDFPage.PushGraphicsStack;
begin
  AddObject(TPDFPushGraphicsStack.Create(Document));
end;

procedure TPDFPage.PopGraphicsStack;
begin
  AddObject(TPDFPopGraphicsStack.Create(Document));
end;

procedure TPDFPage.MoveTo(x, y: TPDFFloat);
var
  p1: TPDFCoord;
begin
  p1 := Matrix.Transform(x, y);
  DoUnitConversion(p1);
  AddObject(TPDFMoveTo.Create(Document, p1.x, p1.y));
end;

procedure TPDFPage.MoveTo(APos: TPDFCoord);
begin
  MoveTo(APos.X, APos.Y);
end;

procedure TPDFPage.LineTo(x, y: TPDFFloat);

var
  p1: TPDFCoord;

begin
  p1 := Matrix.Transform(x, y);
  DoUnitConversion(p1);
  AddObject(TPDFFreeFormString.Create(Document,
    PDFMatrixFloatStr(p1.X) + ' ' + PDFMatrixFloatStr(p1.Y) + ' l' + CRLF));
end;


procedure TPDFPage.LineTo(APos: TPDFCoord);

begin
  LineTo(APos.X, APos.Y);
end;


procedure TPDFPage.DrawImageXObject(const ANumber: Integer);

begin
  AddObject(TPDFFreeFormString.Create(Document,
    '/I' + IntToStr(ANumber) + ' Do' + CRLF));
end;


procedure TPDFPage.CubicCurveTo(const xCtrl1, yCtrl1, xCtrl2, yCtrl2, xTo, yTo, ALineWidth: TPDFFloat; AStroke: Boolean);
var
  p1, p2, p3: TPDFCoord;
begin
  p1 := Matrix.Transform(xCtrl1, yCtrl1);
  DoUnitConversion(p1);
  p2 := Matrix.Transform(xCtrl2, yCtrl2);
  DoUnitConversion(p2);
  p3 := Matrix.Transform(xTo, yTo);
  DoUnitConversion(p3);
  AddObject(TPDFCurveC.Create(Document, p1.x, p1.y, p2.x, p2.y, p3.x, p3.y, ALineWidth, AStroke));
end;

procedure TPDFPage.CubicCurveTo(ACtrl1, ACtrl2, ATo: TPDFCoord; const ALineWidth: TPDFFloat; AStroke: Boolean);
begin
  CubicCurveTo(ACtrl1.X, ACtrl1.Y, ACtrl2.X, ACtrl2.Y, ATo.X, ATo.Y, ALineWidth, AStroke);
end;

procedure TPDFPage.CubicCurveToV(xCtrl2, yCtrl2, xTo, yTo: TPDFFloat; const ALineWidth: TPDFFloat; AStroke: Boolean);
var
  p2, p3: TPDFCoord;
begin
  p2 := Matrix.Transform(xCtrl2, yCtrl2);
  DoUnitConversion(p2);
  p3 := Matrix.Transform(xTo, yTo);
  DoUnitConversion(p3);
  AddObject(TPDFCurveV.Create(Document, p2.x, p2.y, p3.x, p3.y, ALineWidth, AStroke));
end;

procedure TPDFPage.CubicCurveToV(ACtrl2, ATo: TPDFCoord; const ALineWidth: TPDFFloat; AStroke: Boolean);
begin
  CubicCurveToV(ACtrl2.X, ACtrl2.Y, ATo.X, ATo.Y, ALineWidth, AStroke);
end;

procedure TPDFPage.CubicCurveToY(xCtrl1, yCtrl1, xTo, yTo: TPDFFloat; const ALineWidth: TPDFFloat; AStroke: Boolean);
var
  p1, p3: TPDFCoord;
begin
  p1 := Matrix.Transform(xCtrl1, yCtrl1);
  DoUnitConversion(p1);
  p3 := Matrix.Transform(xTo, yTo);
  DoUnitConversion(p3);
  AddObject(TPDFCurveY.Create(Document, p1.x, p1.y, p3.x, p3.y, ALineWidth, AStroke));
end;

procedure TPDFPage.CubicCurveToY(ACtrl1, ATo: TPDFCoord; const ALineWidth: TPDFFloat; AStroke: Boolean);
begin
  CubicCurveToY(ACtrl1.X, ACtrl1.Y, ATo.X, ATo.Y, ALineWidth, AStroke);
end;

procedure TPDFPage.ConcatMatrix(const A, B, C, D, E, F: TPDFFloat);

var
  M: TPDFTransformMatrix;

begin
  M.A := A;
  M.B := B;
  M.C := C;
  M.D := D;
  M.E := E;
  M.F := F;
  ConcatMatrix(M);
end;


procedure TPDFPage.ConcatMatrix(const AMatrix: TPDFTransformMatrix);

begin
  AddObject(TPDFFreeFormString.Create(Document,
    PDFMatrixStr(AMatrix) + ' cm' + CRLF));
end;


procedure TPDFPage.FillPath;

begin
  AddObject(TPDFFreeFormString.Create(Document, 'f' + CRLF));
end;


procedure TPDFPage.FillEvenOddPath;

begin
  AddObject(TPDFFreeFormString.Create(Document, 'f*' + CRLF));
end;


procedure TPDFPage.ClipPathEvenOdd;

begin
  AddObject(TPDFFreeFormString.Create(Document, 'W* n' + CRLF));
end;


procedure TPDFPage.SetLineWidth(const AWidth: TPDFFloat);

begin
  AddObject(TPDFFreeFormString.Create(Document,
    PDFMatrixFloatStr(AWidth) + ' w' + CRLF));
end;


procedure TPDFPage.SetDashPattern(const APattern: TDashArray;
  const APhase: TPDFFloat);

var
  S: String;
  I: Integer;

begin
  S := '';
  for I := 0 to Length(APattern) - 1 do
    begin
    if S <> '' then
      S := S + ' ';
    S := S + PDFMatrixFloatStr(APattern[I]);
    end;
  AddObject(TPDFFreeFormString.Create(Document,
    '[' + S + '] ' + PDFMatrixFloatStr(APhase) + ' d' + CRLF));
end;


procedure TPDFPage.SetGraphicsState(const AIndex: Integer);

begin
  AddObject(TPDFFreeFormString.Create(Document,
    '/GS' + IntToStr(AIndex) + ' gs' + CRLF));
end;


procedure TPDFPage.PaintShading(const AIndex: Integer);

begin
  AddObject(TPDFFreeFormString.Create(Document,
    '/Sh' + IntToStr(AIndex) + ' sh' + CRLF));
end;


procedure TPDFPage.DrawForm(const AIndex: Integer);

begin
  AddObject(TPDFFreeFormString.Create(Document,
    '/Fm' + IntToStr(AIndex) + ' Do' + CRLF));
end;


procedure TPDFPage.SetPatternFill(const AIndex: Integer);

begin
  AddObject(TPDFFreeFormString.Create(Document,
    '/Pattern cs /P' + IntToStr(AIndex) + ' scn' + CRLF));
end;


procedure TPDFPage.SetPatternStroke(const AIndex: Integer);

begin
  AddObject(TPDFFreeFormString.Create(Document,
    '/Pattern CS /P' + IntToStr(AIndex) + ' SCN' + CRLF));
end;


procedure TPDFPage.WriteRawContent(const AContent: String);

begin
  AddObject(TPDFFreeFormString.Create(Document, AContent));
end;


procedure TPDFPage.AddExternalLink(const APosX, APosY, AWidth, AHeight: TPDFFloat;
    const AURI: string; ABorder: boolean);
var
  an: TPDFAnnot;
  p1, p2: TPDFCoord;
begin
  p1 := Matrix.Transform(APosX, APosY);
  DoUnitConversion(p1);
  p2.X := AWidth;
  p2.Y := AHeight;
  DoUnitConversion(p2);
  an := TPDFAnnot.Create(Document, p1.X, p1.Y, p2.X, p2.Y, AURI, ABorder);
  Annots.Add(an);
end;

procedure TPDFPage.AddInternalLink(const APosX, APosY, AWidth, AHeight: TPDFFloat;
    const APageIndex: Integer; ABorder: boolean);
begin
  // preserves source compatibility for existing calling code: keeps using the
  // corrected destination (gdmFixedTop), since the pre-fix behaviour did not
  // reliably work as a GoTo action on any viewer. Call the other overload
  // with gdmLegacy explicitly if you specifically need the old byte-for-byte
  // output.
  AddInternalLink(APosX, APosY, AWidth, AHeight, APageIndex, gdmFixedTop, ABorder);
end;

procedure TPDFPage.AddInternalLink(const APosX, APosY, AWidth, AHeight: TPDFFloat;
    const APageIndex: Integer; const ADestMode: TPDFGoToDestMode; ABorder: boolean);
var
  an: TPDFAnnot;
  p1, p2: TPDFCoord;
begin
  p1 := Matrix.Transform(APosX, APosY);
  DoUnitConversion(p1);
  p2.X := AWidth;
  p2.Y := AHeight;
  DoUnitConversion(p2);
  an := TPDFAnnot.Create(Document, p1.X, p1.Y, p2.X, p2.Y, '', ABorder, False);
  an.FDestPageIndex := APageIndex;
  an.FDestMode := ADestMode;
  Annots.Add(an);
end;

{ Resolves the /DA font and color from Field.SetFont and Style, completed by the page's LastFont and text color. }
procedure ResolveAcroFieldFont(APage: TPDFPage; AField: TPDFAcroField);
var
  lFontIdx: Integer;
  lSize: TPDFFloat;
  lFamily: TPDFAcroFontFamily;
  lBold, lItalic: Boolean;
begin
  lSize := 0;
  if AField.FFontSize >= 0 then
    lSize := AField.FFontSize
  else if Assigned(APage.LastFont) then
    lSize := APage.LastFont.FontSize;
  lFontIdx := AField.FFontIndex;
  if (lFontIdx < 0) and Assigned(APage.LastFont) then
    lFontIdx := APage.LastFont.FontIndex;
  lFamily := affHelvetica;
  lBold := False;
  lItalic := False;
  if lFontIdx >= 0 then
    StdFontToAcroFont(APage.Document.Fonts[lFontIdx].Name, lFamily, lBold, lItalic);
  if AField.FStyle.FColor <> clPDFNone then
    AField.FDAColor := AField.FStyle.FColor
  else
    AField.FDAColor := APage.FLastFontColor;
  AField.FDASize := lSize;
  AField.FDAFamily := lFamily;
  AField.FDABold := lBold or AField.FBold;
  AField.FDAItalic := lItalic or AField.FItalic;
end;

{ Index of the option equal to AValue (case sensitive), -1 if there is none. }
function AcroOptionIndex(AOptions: TStrings; const AValue: String): Integer;
var
  i: Integer;
begin
  Result := -1;
  for i := 0 to AOptions.Count - 1 do
    if AOptions[i] = AValue then
    begin
      Result := i;
      Exit;
    end;
end;

{ Common part of Draw*Field: all checks are done before the annotation is modified. }
procedure DrawAcroField(APage: TPDFPage; AAnnot: TPDFAnnot; const AKind: TPDFAnnotKind;
  const APosX, APosY, AWidth, AHeight: TPDFFloat; const AName: String;
  const ADeltaX: TPDFFloat = 0; const ADeltaY: TPDFFloat = 0);
var
  p1, p2, p3: TPDFCoord;
  lRadioIdx, i, k: Integer;
  lListIdx: array of Integer;
begin
  if APage.Annots.IndexOf(AAnnot) < 0 then
    raise EPDF.Create(rsErrAnnotNotOnPage);
  if AAnnot.FKind <> akEmpty then
    raise EPDF.Create(rsErrAnnotAlreadyDrawn);
  if AName = '' then
    raise EPDF.Create(rsErrFieldNameRequired);
  lRadioIdx := -1;
  if AKind = akWidgetRadio then
  begin
    if AAnnot.Field.Options.Count = 0 then
      raise EPDF.Create(rsErrRadioNoOptions);
    if AAnnot.Field.Value <> '' then
    begin
      for i := 0 to AAnnot.Field.Options.Count - 1 do
        if AAnnot.Field.Options[i] = AAnnot.Field.Value then
        begin
          lRadioIdx := i;
          Break;
        end;
      if lRadioIdx < 0 then
        raise EPDF.Create(rsErrRadioValueNotInOptions);
    end;
  end;
  SetLength(lListIdx, 0);
  if AKind = akWidgetListBox then
  begin
    if AAnnot.Field.Options.Count = 0 then
      raise EPDF.Create(rsErrListNoOptions);
    if AAnnot.Field.MultiSelect then
    begin
      for k := 0 to AAnnot.Field.Values.Count - 1 do
        if AcroOptionIndex(AAnnot.Field.Options, AAnnot.Field.Values[k]) < 0 then
          raise EPDF.Create(rsErrListValueNotInOptions);
      // the selected options, in ascending order
      for i := 0 to AAnnot.Field.Options.Count - 1 do
        if AcroOptionIndex(AAnnot.Field.Values, AAnnot.Field.Options[i]) >= 0 then
        begin
          SetLength(lListIdx, Length(lListIdx) + 1);
          lListIdx[High(lListIdx)] := i;
        end;
    end
    else if AAnnot.Field.Value <> '' then
    begin
      k := AcroOptionIndex(AAnnot.Field.Options, AAnnot.Field.Value);
      if k < 0 then
        raise EPDF.Create(rsErrListValueNotInOptions);
      SetLength(lListIdx, 1);
      lListIdx[0] := k;
    end;
  end;
  if AKind in [akWidgetText, akWidgetCombo, akWidgetListBox] then
    ResolveAcroFieldFont(APage, AAnnot.Field);
  p1 := APage.Matrix.Transform(APosX, APosY);
  APage.DoUnitConversion(p1);
  p3 := APage.Matrix.Transform(APosX + ADeltaX, APosY + ADeltaY);
  APage.DoUnitConversion(p3);
  p2.X := AWidth;
  p2.Y := AHeight;
  APage.DoUnitConversion(p2);
  AAnnot.FLeft := p1.X;
  AAnnot.FBottom := p1.Y;
  AAnnot.FWidth := p2.X;
  AAnnot.FHeight := p2.Y;
  AAnnot.FRadioDX := p3.X - p1.X;
  AAnnot.FRadioDY := p3.Y - p1.Y;
  AAnnot.Field.FRadioIndex := lRadioIdx;
  AAnnot.Field.FListIndexes := lListIdx;
  AAnnot.Field.FName := AName;
  AAnnot.FKind := AKind;
end;

Procedure TPDFPage.DrawTextField(const AAnnot: TPDFAnnot; const APosX, APosY, AWidth, AHeight: TPDFFloat;
  const AName: String);
begin
  DrawAcroField(Self, AAnnot, akWidgetText, APosX, APosY, AWidth, AHeight, AName);
end;

Procedure TPDFPage.DrawCheckBoxField(const AAnnot: TPDFAnnot; const APosX, APosY, AWidth, AHeight: TPDFFloat;
  const AName: String);
begin
  DrawAcroField(Self, AAnnot, akWidgetCheckBox, APosX, APosY, AWidth, AHeight, AName);
end;

Procedure TPDFPage.DrawComboBoxField(const AAnnot: TPDFAnnot; const APosX, APosY, AWidth, AHeight: TPDFFloat;
  const AName: String);
begin
  DrawAcroField(Self, AAnnot, akWidgetCombo, APosX, APosY, AWidth, AHeight, AName);
end;

Procedure TPDFPage.DrawListBoxField(const AAnnot: TPDFAnnot; const APosX, APosY, AWidth, AHeight: TPDFFloat;
  const AName: String);
begin
  DrawAcroField(Self, AAnnot, akWidgetListBox, APosX, APosY, AWidth, AHeight, AName);
end;

Procedure TPDFPage.DrawRadioField(const AAnnot: TPDFAnnot; const APosX, APosY, AWidth, AHeight: TPDFFloat;
  const AName: String; const ADeltaX, ADeltaY: TPDFFloat);
begin
  DrawAcroField(Self, AAnnot, akWidgetRadio, APosX, APosY, AWidth, AHeight, AName, ADeltaX, ADeltaY);
end;
function TPDFPage.GetPaperHeight: TPDFFloat;
begin
  case FUnitOfMeasure of
    uomMillimeters:
      begin
        Result := PDFtoMM(Paper.H);
      end;
    uomCentimeters:
      begin
        Result := PDFtoCM(Paper.H);
      end;
    uomInches:
      begin
        Result := PDFtoInches(Paper.H);
      end;
    uomPixels:
      begin
        Result := Paper.H;
      end;
  end;
end;

function TPDFPage.HasImages: Boolean;

Var
  I,M : Integer;
begin
  Result:=False;
  M:=ObjectCount;
  I:=0;
  While (Not Result) and (I<M) do
    begin
    Result:=FObjects[i] is TPDFImage;
    Inc(I);
    end;
end;

{ TPDFFontDefs }

function TPDFFontDefs.GetF(AIndex : Integer): TPDFFont;
begin
  Result:=Items[AIndex] as TPDFFont;
end;

function TPDFFontDefs.FindFont(const AName: string): integer;
var
  i:integer;
begin
  Result:=-1;
  for i := 0 to Count-1 do
  begin
    if GetF(i).Name = AName then
    begin
      Result := i;
      Exit;
    end;
  end;
end;

function TPDFFontDefs.AddFontDef: TPDFFont;
begin
  Result:=Add as TPDFFont;
end;

{ TPDFSection }

function TPDFSection.GetP(AIndex : Integer): TPDFPage;
begin
  If Assigned(FPages) then
    Result:=TPDFPage(FPages[Aindex])
  else
    Raise EPDF.CreateFmt(rsErrInvalidSectionPage,[AIndex]);
end;

function TPDFSection.GetP: Integer;
begin
  if Assigned(FPages) then
    Result:=FPages.Count
  else
    Result:=0;
end;

destructor TPDFSection.Destroy;
begin
  FreeAndNil(FPages);
  FreeAndNil(FPageTitles);
  inherited Destroy;
end;

procedure TPDFSection.AddPage(APage: TPDFPage);
begin
  if Not Assigned(FPages) then
    FPages:=TFPList.Create;
  FPages.Add(APage);
end;

procedure TPDFSection.SetPageTitle(AIndex: Integer; const ATitle: string);
begin
  if not Assigned(FPageTitles) then
  begin
    FPageTitles := TStringList.Create;
    // pre-fill with empty strings so index access is always valid
    while FPageTitles.Count <= AIndex do
      FPageTitles.Add('');
  end
  else
    while FPageTitles.Count <= AIndex do
      FPageTitles.Add('');
  FPageTitles[AIndex] := ATitle;
end;

function TPDFSection.GetPageTitle(AIndex: Integer): string;
begin
  if Assigned(FPageTitles) and (AIndex < FPageTitles.Count) then
    Result := FPageTitles[AIndex]
  else
    Result := '';
end;

{ TPDFSectionList }

function TPDFSectionList.GetS(AIndex : Integer): TPDFSection;
begin
  Result:=Items[AIndex] as TPDFSection
end;

function TPDFSectionList.AddSection: TPDFSection;
begin
  Result:=Add as TPDFSection;
end;

{ TPDFDocumentObject }

constructor TPDFDocumentObject.Create(const ADocument: TPDFDocument);
begin
  inherited Create(ADocument);
  FDocument:=ADocument;
  if Assigned(FDocument) then
    FLineCapStyle := FDocument.LineCapStyle;
end;

procedure TPDFDocumentObject.SetWidth(AWidth: TPDFFloat; AStream : TStream);

Var
  S : String;
begin
  S:=FloatStr(AWidth)+' w'; // stroke width
  if (S<>Document.CurrentWidth) then
    begin
    WriteString(IntToStr(Ord(FLineCapStyle))+' J'+CRLF, AStream); //set line cap
    WriteString(S+CRLF, AStream);
    Document.CurrentWidth:=S;
    end;
end;

class procedure TPDFObject.WriteString(const AValue: RawByteString; AStream: TStream);
var
  L: SizeInt;

begin
  L:=Length(AValue);
  if L>0 then
    AStream.WriteBuffer(AValue[1],L);
end;

// Font=Name-Size:x:y
function ExtractBaseFontName(const AValue: string): string;
var
  FontName, S1, S2: string;
  P : Integer;

begin
  P:=RPos('-', AValue);
  if (P>0) then
    FontName:=Copy(AValue,1,P-1)
  else
    FontName:='';
  P:=Pos(':',AValue); // First attribute
  if (P>0) then
    begin
    S1:=Copy(AValue,P+1,Length(AValue)-P);
    S1:=Upcase(S1[1])+Copy(S1,2,Pred(Length(S1)));
    P:=Pos(':',S1);
    if (P>0) then
      begin
      S2:=Copy(S1,P+1,Length(S1)-P);
      if Length(S2)>0 then
        S2[1]:=Upcase(S2[1]);
      S1:=Copy(S1,1,P-1);
      if Length(S1)>0 then
        S1[1]:=Upcase(S1[1]);
      S1:=S1+S2;
      end;
    S1:='-'+S1;
    end;
  Result:=FontName+S1;
end;

{ TPDFImageItem }

procedure TPDFImageItem.SetImage(AValue: TFPCustomImage);
begin
  if FImage=AValue then Exit;
  FImage:=AValue;
  SetLength(FStreamed,0);
end;

function TPDFImageItem.GetStreamed: TBytes;

Var
  Opts : TPDFImageStreamOptions;

begin
  Opts:=[];
  if Length(FStreamed)=0 then
    begin
    if Collection.Owner is TPDFDocument then
      Opts:=TPDFDocument(Collection.Owner).ImageStreamOptions
    else
      Opts:=[isoCompressed,isoTransparent];
    CreateStreamedData(Opts);
    end;
  Result:=FStreamed;
end;

function TPDFImageItem.GetStreamedMask: TBytes;
begin
  GetStreamed; // calls CreateStreamedData
  Result:=FStreamedMask;
end;

function TPDFImageItem.GetHeight: Integer;
begin
  If Assigned(FImage) then
    Result:=FImage.Height
  else
    Result:=FHeight;
end;

function TPDFImageItem.GetWidth: Integer;
begin
  If Assigned(FImage) then
    Result:=FImage.Width
  else
    Result:=FWidth;
end;

procedure TPDFImageItem.SetStreamed(AValue: TBytes);
begin
  If AValue=FStreamed then exit;
  SetLength(FStreamed,0);
  FStreamed:=AValue;
end;

procedure TPDFImageItem.SetStreamedMask(const AValue: TBytes;
  const ACompression: TPDFImageCompression);
begin
  If AValue=FStreamedMask then exit;
  SetLength(FStreamedMask,0);
  FStreamedMask:=AValue;
  FCompressionMask:=ACompression;
end;

function TPDFImageItem.WriteImageStream(AStream: TStream): int64;
begin
  Result:=WriteStream(FStreamed, AStream);
end;

function TPDFImageItem.WriteMaskStream(AStream: TStream): int64;
begin
  Result:=WriteStream(FStreamedMask, AStream);
end;

destructor TPDFImageItem.Destroy;
begin
  if FOwnsImage then
    FreeAndNil(FImage);
  inherited Destroy;
end;

procedure TPDFImageItem.CreateStreamedData(AUseCompression: Boolean);

begin
  CreateStreamedData([isoCompressed]);
end;

Procedure TPDFImageItem.CreateStreamedData(aOptions : TPDFImageStreamOptions);


  function NeedsTransparency: Boolean;
  var
    Y, X: Integer;
  begin
    for Y:=0 to FHeight-1 do
      for X:=0 to FWidth-1 do
        begin
        if Image.Colors[x,y].alpha < $FFFF then // has alpha channel
          Exit(True);
        end;
    Result:=False;
  end;

  procedure CreateStream(out MS: TMemoryStream; out Str: TStream;
    out Compression: TPDFImageCompression);
  begin
    MS := TMemoryStream.Create;
    if (isoCompressed in aOptions) then
      begin
      Compression := icDeflate;
      Str := Tcompressionstream.create(cldefault, MS);
      end
    else
      begin
      Compression := icNone;
      Str := MS;
      end;
  end;

  procedure StreamToBuffer(const MS: TMemoryStream; var Str: TStream; out Buffer: TBytes);
  begin
    if Str<>MS then
      Str.Free;
    Str := nil;
    SetLength(Buffer, MS.Size);
    MS.Position := 0;
    if MS.Size>0 then
      MS.ReadBuffer(Buffer[0], MS.Size);
  end;

Var
  X,Y : Integer;
  C : TFPColor;
  MS,MSMask : TMemoryStream;
  Str,StrMask : TStream;
  CWhite : TFPColor; // white color
  CreateMask : Boolean;
begin
  FillMem(@CWhite, SizeOf(CWhite), $FF);
  FWidth:=Image.Width;
  FHeight:=Image.Height;
  CreateMask:=(isoTransparent in aOptions) and NeedsTransparency;
  MS := nil;
  Str := nil;
  MSMask := nil;
  StrMask := nil;
  try
    CreateStream(MS, Str, FCompression);
    if CreateMask then
      CreateStream(MSMask, StrMask, FCompressionMask);
    for Y:=0 to FHeight-1 do
      for X:=0 to FWidth-1 do
        begin
        C:=Image.Colors[x,y];
        if CreateMask then
          StrMask.WriteByte(C.Alpha shr 8)
        else
        if (C.alpha < $FFFF) then // remove alpha channel - assume white background
          C := AlphaBlend(CWhite, C);

        Str.WriteByte(C.Red shr 8);
        Str.WriteByte(C.Green shr 8);
        Str.WriteByte(C.Blue shr 8);
        end;
    StreamToBuffer(MS, Str, FStreamed);
    if CreateMask then
      StreamToBuffer(MSMask, StrMask, FStreamedMask);
  finally
    Str.Free;
    StrMask.Free;
    MS.Free;
    MSMask.Free;
  end;
end;

procedure TPDFImageItem.SetRawImage(AWidth, AHeight: Integer;
  const ARGB: TBytes; const AAlpha: TBytes);

  function Packed_(const ABytes: TBytes; ACompress: Boolean;
    out ACompression: TPDFImageCompression): TBytes;
  var
    MS: TMemoryStream;
    Str: TStream;
  begin
    Result := nil;
    if not ACompress then
      begin
      ACompression := icNone;
      Exit(Copy(ABytes, 0, Length(ABytes)));
      end;
    ACompression := icDeflate;
    MS := TMemoryStream.Create;
    try
      Str := Tcompressionstream.create(cldefault, MS);
      try
        if Length(ABytes) > 0 then
          Str.WriteBuffer(ABytes[0], Length(ABytes));
      finally
        Str.Free;
      end;
      SetLength(Result, MS.Size);
      MS.Position := 0;
      if MS.Size > 0 then
        MS.ReadBuffer(Result[0], MS.Size);
    finally
      MS.Free;
    end;
  end;

var
  lCompress: Boolean;
  lCompression: TPDFImageCompression;

begin
  if Length(ARGB) < AWidth * AHeight * 3 then
    raise EPDF.CreateFmt(rsErrShortImageData, [AWidth * AHeight * 3,
      Length(ARGB)]);
  if (Length(AAlpha) > 0) and (Length(AAlpha) < AWidth * AHeight) then
    raise EPDF.CreateFmt(rsErrShortImageData, [AWidth * AHeight,
      Length(AAlpha)]);
  DetachImage;
  FWidth := AWidth;
  FHeight := AHeight;
  FColorSpace := csDeviceRGB;
  FBitsPerComponent := 8;
  lCompress := False;
  if (Collection is TPDFImages) and (TPDFImages(Collection).Owner <> nil) then
    lCompress := isoCompressed in TPDFImages(Collection).Owner.ImageStreamOptions;
  FStreamed := Packed_(ARGB, lCompress, lCompression);
  FCompression := lCompression;
  if Length(AAlpha) > 0 then
    SetStreamedMask(Packed_(AAlpha, lCompress, lCompression), lCompression)
  else
    SetStreamedMask(nil, icNone);
end;


Procedure TPDFImageItem.DetachImage;
begin
  FImage := nil;
end;

function TPDFImageItem.WriteStream(const AStreamedData: TBytes;
  AStream: TStream): int64;
var
  Img : TBytes;
begin
  TPDFObject.WriteString(CRLF+'stream'+CRLF,AStream);
  Img:=AStreamedData;
  Result:=Length(Img);
  AStream.WriteBuffer(Img[0],Result);
  TPDFObject.WriteString(CRLF, AStream);
  TPDFObject.WriteString('endstream', AStream);
end;

constructor TPDFImageItem.Create(ACollection: TCollection);
begin
  inherited Create(ACollection);

  FColorSpace:= csDeviceRGB;
  FBitsPerComponent:= 8;
end;

function TPDFImageItem.Equals(AImage: TFPCustomImage): boolean;
var
  x, y: Integer;
begin
  if AImage = nil then
  begin
    Result := False;
    exit;
  end;

  { if dimensions don't match, we know we can exit early }
  Result := (Image.Width = AImage.Width) and (Image.Height = AImage.Height);
  if not Result then
    Exit;

  for y := 0 to Image.Height-1 do
    for x := 0 to Image.Width-1 do
      if Image.Colors[x, y] <> AImage.Colors[x, y] then
      begin
        Result := False;
        Exit;
      end;
end;

function TPDFImageItem.GetHasMask: Boolean;
begin
  Result := Length(FStreamedMask)>0;
end;

{ TPDFImages }

function TPDFImages.GetI(AIndex : Integer): TPDFImageItem;
begin
  Result:=Items[AIndex] as TPDFImageItem;
end;

function TPDFImages.GetOwner: TPersistent;
begin
  Result := FOwner;
end;

function TPDFImages.AddImageItem: TPDFImageItem;
begin
  Result:=Add as TPDFImageItem;
end;

function TPDFImages.AddRawImage(AWidth, AHeight: Integer;
  const ARGB: TBytes; const AAlpha: TBytes): Integer;

var
  I: TPDFImageItem;

begin
  I := AddImageItem;
  I.SetRawImage(AWidth, AHeight, ARGB, AAlpha);
  Result := Count - 1;
end;


function TPDFImages.AddJPEGStream(const AStream: TStream; Width, Height: Integer
  ): Integer;
Var
  IP : TPDFImageItem;

begin
  IP:=AddImageItem;
  IP.FWidth := Width;
  IP.FHeight := Height;
  IP.FCompression := icJPEG;
  SetLength(IP.FStreamed, AStream.Size-AStream.Position);
  if Length(IP.FStreamed)>0 then
    AStream.ReadBuffer(IP.FStreamed[0], Length(IP.FStreamed));
  Result:=Count-1;
end;

constructor TPDFImages.Create(AOwner: TPDFDocument;
  AItemClass: TCollectionItemClass);
begin
  inherited Create(AItemClass);
  FOwner := AOwner;
end;

function TPDFImages.AddFromFile(const AFileName: String; KeepImage: Boolean): Integer;

  {$IF NOT (FPC_FULLVERSION >= 30101)}
  function FindReaderFromExtension(const extension: String): TFPCustomImageReaderClass;
  var
    s: string;
    r: integer;
  begin
    extension := lowercase (extension);
    if (extension <> '') and (extension[1] = '.') then
      system.delete (extension,1,1);
    with ImageHandlers do
      begin
        r := count-1;
        s := extension + ';';
        while (r >= 0) do
          begin
          Result := ImageReader[TypeNames[r]];
          if (pos(s,{$if (FPC_FULLVERSION = 20604)}Extentions{$else}Extensions{$endif}[TypeNames[r]]+';') <> 0) then
            Exit;
          dec (r);
          end;
      end;
    Result := nil;
  end;

  function FindReaderFromFileName(const filename: String): TFPCustomImageReaderClass;
  begin
    Result := FindReaderFromExtension(ExtractFileExt(filename));
  end;
  {$ENDIF}

var
  FS: TFileStream;

begin
  FS := TFileStream.Create(AFileName, fmOpenRead or fmShareDenyNone);
  try
    Result := AddFromStream(FS,
      {$IF (FPC_FULLVERSION >= 30101)}TFPCustomImage.{$ENDIF}FindReaderFromFileName(AFileName), KeepImage);
  finally
    FS.Free;
  end;
end;

function TPDFImages.AddFromStream(const AStream: TStream;
  Handler: TFPCustomImageReaderClass; KeepImage: Boolean): Integer;

Var
  I : TFPMemoryImage;
  IP : TPDFImageItem;
  JPEG : TFPReaderJPEG;
  Reader: TFPCustomImageReader;
  {$IF (FPC_FULLVERSION >= 30101)}
  Size : TPoint;
  {$ELSE}
  startPos: Int64;
  {$ENDIF}

begin
  if (poUseRawJPEG in Owner.Options) and Handler.InheritsFrom(TFPReaderJPEG) then
  begin
    JPEG := TFPReaderJPEG.Create;
    try
      {$IF (FPC_FULLVERSION >= 30101)}
      Size := JPEG.ImageSize(AStream);
      Result := AddJPEGStream(AStream, Size.X, Size.Y);
      {$ELSE}
      I:=TFPMemoryImage.Create(0,0);
      try
        startPos := AStream.Position;
        I.LoadFromStream(AStream, JPEG);
        AStream.Position := startPos;
        Result := AddJPEGStream(AStream, I.Width, I.Height);
      finally
        I.Free;
      end;
      {$ENDIF}
    finally
      JPEG.Free;
    end;
  end else
  begin
    IP:=AddImageItem;
    I:=TFPMemoryImage.Create(0,0);
    if not Assigned(Handler) then
      raise EPDF.Create(rsErrNoImageReader);
    Reader := Handler.Create;
    try
      I.LoadFromStream(AStream, Reader);
    finally
      Reader.Free;
    end;
    IP.Image:=I;
    if KeepImage then
      IP.OwnsImage := True
    else
      begin
      IP.CreateStreamedData(Owner.ImageStreamOptions);
      IP.DetachImage; // not through property, that would clear the image
      i.Free;
      end;
  end;
  Result:=Count-1;
end;

{ TPDFObject }

constructor TPDFObject.Create(const ADocument: TPDFDocument);
begin
  If Assigned(ADocument) then
    Inc(ADocument.FObjectCount);
end;

{ We opted to use the Str() function instead of FormatFloat(), because it is
  considerably faster. This also works around the problem of locale specific
  DecimalSeparator causing float formatting problems in the generated PDF. }
class function TPDFObject.FloatStr(F: TPDFFloat): String;
begin
  if ((Round(F*1000) mod 1000)=0) then
    Str(F:5:0,Result)
  else
    Str(F:5:3,Result);
  result := trim(Result);
end;

procedure TPDFObject.Write(const AStream: TStream);
begin
  Assert(AStream<>Nil);
end;

procedure TPDFBoolean.Write(const AStream: TStream);
begin
  if FValue then
    WriteString('true', AStream)
  else
    WriteString('false', AStream);
end;

constructor TPDFBoolean.Create(Const ADocument : TPDFDocument; const AValue: Boolean);
begin
  inherited Create(ADocument);
  FValue:=AValue;
end;

procedure TPDFNull.Write(const AStream: TStream);
begin
  WriteString('null', AStream);
end;

procedure TPDFInteger.Write(const AStream: TStream);
begin
  WriteString(IntToStr(FInt), AStream);
end;

procedure TPDFInteger.Inc;
begin
  system.Inc(FInt);
end;

constructor TPDFInteger.Create(Const ADocument : TPDFDocument; const AValue: integer);
begin
  inherited Create(ADocument);
  FInt:=AValue;
end;

procedure TPDFFloatObject.Write(const AStream: TStream);
begin
  WriteString(FloatStr(FValue), AStream);
end;

constructor TPDFFloatObject.Create(const ADocument: TPDFDocument; const AValue: TPDFFloat);
begin
  inherited Create(ADocument);

  FValue:= AValue;
end;

procedure TPDFReference.Write(const AStream: TStream);
begin
  WriteString(IntToStr(FValue)+' 0 R', AStream);
end;

constructor TPDFReference.Create(Const ADocument : TPDFDocument; const AValue: integer);
begin
  inherited Create(ADocument);
  FValue:=AValue;
end;

procedure TPDFName.Write(const AStream: TStream);
begin
  if FName <> '' then
    if Pos('Length1', FName) > 0 then
      WriteString('/Length1', AStream)
    else
    begin
      WriteString('/', AStream);
      if FMustEscape then
        WriteString(ConvertCharsToHex, AStream)
      else
        WriteString(FName, AStream);
    end;
end;

constructor TPDFName.Create(const ADocument: TPDFDocument; const AValue: string; const AMustEscape: boolean = True);
begin
  inherited Create(ADocument);
  FName:=AValue;
  FMustEscape := AMustEscape;
end;

function TPDFName.ConvertCharsToHex: string;
var
  s: string;
  i: integer;
  d: integer;
begin
  s := '';
  for i := 1 to Length(Name) do
  begin
    d := Ord(Name[i]);
    if (d < 33) or (d > 126) then
      s := s + '#' + IntToHex(d, 2)
    else
      s := s + Name[i];
  end;
  Result := s;
end;

{ TPDFAbstractString }

function TPDFAbstractString.InsertEscape(const AValue: string): string;
var
  S: string;
begin
  Result:='';
  S:=AValue;
  if Pos('\', S) > 0 then
    S:=AnsiReplaceStr(S, '\', '\\');
  if Pos('(', S) > 0 then
    S:=AnsiReplaceStr(S, '(', '\(');
  if Pos(')', S) > 0 then
    S:=AnsiReplaceStr(S, ')', '\)');
  Result:=S;
end;

{ TPDFString }

function TPDFString.GetCPValue: RAwByteString;
begin
  if FCPValue='' then
    begin
    FCPValue:=Value;
    SetCodePage(FCPValue, 1252);
    end;
  Result:=FCPValue;
end;

procedure TPDFString.Write(const AStream: TStream);
var
  s: RawByteString;
begin
  // TPDFText uses hardcoded WinAnsiEncoding (=win-1252), we have to convert to 1252 as well and not to ansi (that is not always 1252)
  s :=CPValue;
  WriteString('(', AStream);
  WriteString(s, AStream);
  WriteString(')', AStream);
end;

constructor TPDFString.Create(Const ADocument : TPDFDocument; const AValue: string);
begin
  inherited Create(ADocument);
  FValue := AValue;
  if (Pos('(', FValue) > 0) or (Pos(')', FValue) > 0) or (Pos('\', FValue) > 0) then
    FValue := InsertEscape(FValue);
end;


{ TPDFUTF16String }

constructor TPDFUTF16String.Create(Const ADocument : TPDFDocument; const AValue: Unicodestring; const AFontIndex : Integer);
begin
  inherited Create(ADocument);
  FValue := AValue;
  FFontIndex:=aFontIndex;
end;

function oct_str(b:byte):string;
begin
  Result:='';
  repeat
     Result:=IntToStr(b and $7)+Result;
     b:=b shr 3;
  until b=0;
end;

procedure TPDFUTF16String.Write(const AStream: TStream);
var
  i:integer;
  us:utf8string;
  s:ansistring;
  wv:word;
begin
  us := Utf8Encode(FValue);
  if (length(us)<>length(fValue)) then // quote
  begin
    s:='\376\377'; // UTF-16BE BOM
    for i:=1 to length(fValue) do
    begin
      wv:=word(fValue[i]);
      s:=s+'\'+oct_str(hi(wv));
      s:=s+'\'+oct_str(lo(wv));
    end;
  end else
  begin
    if (Pos('(', FValue) > 0) or (Pos(')', FValue) > 0) or (Pos('\', FValue) > 0) then
      s := InsertEscape(FValue)
    else
      s:=fValue;
  end;

  WriteString('(', AStream);
  WriteString(s, AStream);
  WriteString(')', AStream);
end;



{ TPDFUTF8String }

function TPDFUTF8String.RemapedText: AnsiString;
var
  s: UnicodeString;
begin
  s := UTF8Decode(FValue);
  Result := Document.Fonts[FontIndex].GetGlyphIndices(s);
end;

procedure TPDFUTF8String.Write(const AStream: TStream);
begin
  WriteString('<', AStream);
  WriteString(RemapedText, AStream);
  WriteString('>', AStream);
end;

constructor TPDFUTF8String.Create(const ADocument: TPDFDocument; const AValue: UTF8String; const AFontIndex: integer);
begin
  inherited Create(ADocument);
  FValue := AValue;
  FFontIndex := AFontIndex;
end;

{ TPDFFreeFormString }

procedure TPDFFreeFormString.Write(const AStream: TStream);
var
  s: RawByteString;
begin
  s := FValue;
  SetCodePage(s, 1252);
  WriteString(s, AStream);
end;

constructor TPDFFreeFormString.Create(const ADocument: TPDFDocument; const AValue: string);
begin
  inherited Create(ADocument);
  FValue := AValue;
end;


{ TPDFArray }

procedure TPDFArray.Write(const AStream: TStream);
var
  i: integer;
begin
  WriteString('[', AStream);
  for i:=0 to Pred(FArray.Count) do
    begin
    if i > 0 then
      WriteString(' ', AStream);
    TPDFObject(FArray[i]).Write(AStream);
    end;
  WriteString(']', AStream);
end;

procedure TPDFArray.AddItem(const AValue: TPDFObject);
begin
  FArray.Add(AValue);
end;

procedure TPDFArray.AddIntArray(S: String);

Var
  P : Integer;

begin
  P:=Pos(' ',S);
  while (P>0) do
  begin
    AddItem(Document.CreateInteger(StrToInt(Copy(S,1,Pred(P)))));
    Delete(S,1,P);
    P:=Pos(' ',S);
  end;
  if S <> '' then
    AddItem(Document.CreateInteger(StrToInt(S)));
end;

procedure TPDFArray.AddFreeFormArrayValues(const S: string);
begin
  AddItem(TPDFFreeFormString.Create(nil, S));
end;

constructor TPDFArray.Create(const ADocument: TPDFDocument);
begin
  inherited Create(ADocument);
  FArray:=TFPObjectList.Create;
end;

destructor TPDFArray.Destroy;

begin
  // TPDFInteger, TPDFReference, TPDFName
  FreeAndNil(FArray);
  inherited;
end;

procedure TPDFStream.Write(const AStream: TStream);
var
  i: integer;
begin
  for i:=0 to FItems.Count-1 do
    TPDFObject(FItems[i]).Write(AStream);
end;

procedure TPDFStream.AddItem(const AValue: TPDFObject);
begin
  FItems.Add(AValue);
end;

constructor TPDFStream.Create(Const ADocument : TPDFDocument; OwnsObjects : Boolean = True);
begin
  inherited Create(ADocument);
  FItems:=TFPObjectList.Create(OwnsObjects);
end;

destructor TPDFStream.Destroy;
begin
  FreeAndNil(FItems);
  inherited;
end;

function TPDFEmbeddedFont.GetPointSize: integer;
begin
  Result := Round(StrToFloatDef(FTxtSize, 10));
end;

function TPDFEmbeddedFont.GetFontSize: TPDFFloat;
begin
  Result := StrToFloatDef(FTxtSize, 10);
end;

procedure TPDFEmbeddedFont.Write(const AStream: TStream);
begin
  WriteString('/F'+IntToStr(FTxtFont)+' '+FTxtSize+' Tf'+CRLF, AStream);
end;

Class function TPDFEmbeddedFont.WriteEmbeddedFont(const ADocument: TPDFDocument; const Src: TMemoryStream; const AStream: TStream): int64;
var
  PS: int64;
  CompressedStream: TMemoryStream;
begin
  WriteString(CRLF+'stream'+CRLF, AStream);
  PS:=AStream.Position;
  if poCompressFonts in ADocument.Options then
  begin
    CompressedStream := TMemoryStream.Create;
    CompressStream(Src, CompressedStream);
    CompressedStream.Position := 0;
    CompressedStream.SaveToStream(AStream);
    CompressedStream.Free;
  end
  else
  begin
    Src.Position := 0;
    Src.SaveToStream(AStream);
  end;
  Result:=AStream.Position-PS;
  WriteString(CRLF, AStream);
  WriteString('endstream', AStream);
end;

class function TPDFEmbeddedFont.WriteEmbeddedSubsetFont(const ADocument: TPDFDocument;
    const AFontNum: integer; const AOutStream: TStream): int64;
var
  PS: int64;
  CompressedStream: TMemoryStream;
begin
  if ADocument.Fonts[AFontNum].SubsetFont = nil then
    raise EPDF.Create('WriteEmbeddedSubsetFont: SubsetFont stream was not initialised.');
  WriteString(CRLF+'stream'+CRLF, AOutStream);
  PS := AOutStream.Position;
  if poCompressFonts in ADocument.Options then
  begin
    CompressedStream := TMemoryStream.Create;
    CompressStream(ADocument.Fonts[AFontNum].SubsetFont, CompressedStream);
    CompressedStream.Position := 0;
    CompressedStream.SaveToStream(AOutStream);
    CompressedStream.Free;
  end
  else
  begin
    ADocument.Fonts[AFontNum].SubsetFont.Position := 0;
    TMemoryStream(ADocument.Fonts[AFontNum].SubsetFont).SaveToStream(AOutStream);
  end;
  Result := AOutStream.Position-PS;

  WriteString(CRLF, AOutStream);
  WriteString('endstream', AOutStream);
end;

constructor TPDFEmbeddedFont.Create(const ADocument: TPDFDocument; const APage: TPDFPage; const AFont: integer;
  const ASize: string);
begin
  inherited Create(ADocument);
  FTxtFont := AFont;
  FTxtSize := ASize;
  FPage := APage;
end;

constructor TPDFEmbeddedFont.Create(const ADocument: TPDFDocument; const APage: TPDFPage; const AFont: integer;
  const ASize: TPDFFloat; const ASimulateBold, ASimulateItalic: Boolean);
begin
  inherited Create(ADocument);
  FTxtFont := AFont;
  FTxtSize := FloatStr(ASize);
  FPage := APage;
  FSimulateBold := ASimulateBold;
  FSimulateItalic := ASimulateItalic;
end;

{ TPDFBaseText }

constructor TPDFBaseText.Create(const ADocument: TPDFDocument);
begin
  inherited Create(ADocument);
  FX := 0.0;
  FY := 0.0;
  FFont := nil;
  FDegrees := 0.0;
  FUnderline := False;
  FColor := clBlack;
  FStrikeThrough := False;
end;

{ TPDFText }

function TPDFText.GetTextWidth: single;
var
  i: integer;
  lWidth: double;
  lFontName: string;
  CPV : RawByteString;

begin
  lFontName := Document.Fonts[Font.FontIndex].Name;
  if not Document.IsStandardPDFFont(lFontName) then
    raise EPDF.CreateFmt(rsErrUnknownStdFont, [lFontName]);

  lWidth := 0;
  CPV:=FString.CPValue;
  for i := 1 to Length(CPV) do
    lWidth := lWidth + Document.GetStdFontCharWidthsArray(lFontName)[Ord(CPV[i])];
  Result := lWidth * Font.PointSize / 1540;
end;

function TPDFText.GetTextHeight: single;
var
  lFontName: string;
begin
  lFontName := Document.Fonts[Font.FontIndex].Name;
  Result := 0;
  case lFontName of
    'Courier':                 result := FONT_TIMES_COURIER_CAPHEIGHT;
    'Courier-Bold':            result := FONT_TIMES_COURIER_CAPHEIGHT;
    'Courier-Oblique':         result := FONT_TIMES_COURIER_CAPHEIGHT;
    'Courier-BoldOblique':     result := FONT_TIMES_COURIER_CAPHEIGHT;
    'Helvetica':               result := FONT_HELVETICA_ARIAL_CAPHEIGHT;
    'Helvetica-Bold':          result := FONT_HELVETICA_ARIAL_BOLD_CAPHEIGHT;
    'Helvetica-Oblique':       result := FONT_HELVETICA_ARIAL_ITALIC_CAPHEIGHT;
    'Helvetica-BoldOblique':   result := FONT_HELVETICA_ARIAL_BOLD_ITALIC_CAPHEIGHT;
    'Times-Roman':             result := FONT_TIMES_CAPHEIGHT;
    'Times-Bold':              result := FONT_TIMES_BOLD_CAPHEIGHT;
    'Times-Italic':            result := FONT_TIMES_ITALIC_CAPHEIGHT;
    'Times-BoldItalic':        result := FONT_TIMES_BOLD_ITALIC_CAPHEIGHT;
    'Symbol':                  result := 300;
    'ZapfDingbats':            result := 300;
    else
      raise EPDF.CreateFmt(rsErrUnknownStdFont, [lFontName]);
  end;
  Result := Result * Font.PointSize / 1540;
end;

procedure TPDFText.Write(const AStream: TStream);
var
  t1, t2, t3: string;
  rad, rads, radc: single;
  lWidth: single;
  lTextWidthInMM: single;
  lHeight: single;
  lTextHeightInMM: single;
  lColor: string;
  lLineWidth: string;
begin
  inherited Write(AStream);
  WriteString('BT'+CRLF, AStream);
  if Degrees <> 0.0 then
  begin
    rad := DegToRad(-Degrees);
    sincos(rad, rads, radc);
    t1 := FloatStr(radc);
    t2 := FloatStr(-rads);
    t3 := FloatStr(rads);
    WriteString(Format('%s %s %s %s %s %s Tm', [t1, t2, t3, t1, FloatStr(X), FloatStr(Y)]) + CRLF, AStream);
  end
  else
  begin
    WriteString(FloatStr(X)+' '+FloatStr(Y)+' TD'+CRLF, AStream);
  end;
  FString.Write(AStream);
  WriteString(' Tj'+CRLF, AStream);
  WriteString('ET'+CRLF, AStream);

  if (not Underline) and (not StrikeThrough) then
    Exit;

  // result is in Font Units
  lWidth := GetTextWidth;
  lHeight := GetTextHeight;
  { convert the Font Units to Millimeters. This is also because fontcache DPI (default 96) could differ from PDF DPI (72). }
  lTextWidthInMM := (lWidth * cInchToMM) / gTTFontCache.DPI;
  lTextHeightInMM := (lHeight * cInchToMM) / gTTFontCache.DPI;

  if Degrees <> 0.0 then
    // angled text
    WriteString(Format('q %s %s %s %s %s %s cm', [t1, t2, t3, t1, FloatStr(X), FloatStr(Y)]) + CRLF, AStream)
  else
    // horizontal text
    WriteString(Format('q 1 0 0 1 %s %s cm', [FloatStr(X), FloatStr(Y)]) + CRLF, AStream);

  { set up a pen width and stroke color }
  lColor := TPDFColor.Command(True, Color);
  lLineWidth := FloatStr(mmToPDF(lTextHeightInMM / 12)) + ' w ';
  WriteString(lLineWidth + lColor + CRLF, AStream);

  { line segment is relative to matrix translation coordinate, set above }
  if Underline then
    WriteString(Format('0 -1.5 m %s -1.5 l S', [FloatStr(mmToPDF(lTextWidthInMM))]) + CRLF, AStream);
  if StrikeThrough then
    WriteString(Format('0 %s m %s %0:s l S', [FloatStr(mmToPDF(lTextHeightInMM) / 2), FloatStr(mmToPDF(lTextWidthInMM))]) + CRLF, AStream);

  { restore graphics state to before the translation matrix adjustment }
  WriteString('Q' + CRLF, AStream);
end;

constructor TPDFText.Create(const ADocument: TPDFDocument; const AX, AY: TPDFFloat; const AText: AnsiString;
  const AFont: TPDFEmbeddedFont; const ADegrees: single; const AUnderline: boolean; const AStrikethrough: boolean);
begin
  inherited Create(ADocument);
  X := AX;
  Y := AY;
  Font := AFont;
  Degrees := ADegrees;
  Underline := AUnderline;
  StrikeThrough := AStrikeThrough;
  if Assigned(AFont) and Assigned(AFont.Page) then
    Color := AFont.Page.FLastFontColor;
  FString := ADocument.CreateString(AText);
end;

destructor TPDFText.Destroy;
begin
  FreeAndNil(FString);
  inherited;
end;

{ TPDFUTF8Text }

procedure TPDFUTF8Text.Write(const AStream: TStream);
var
  rad: single;
  lFC: TFPFontCacheItem;
  lWidth: single;
  lTextWidthInMM: single;
  lHeight: single;
  lTextHeightInMM: single;
  lColor: string;
  lLineWidth: string;
  lDescender: single;
  lUnderlinePos, lUnderlineSize, lStrikeOutPos, lStrikeOutSize: Single;
  a1, b1, c1, d1, a2, b2, c2, d2: Single;
begin
  inherited Write(AStream);
  WriteString('q' + CRLF, AStream);
  try
    WriteString('BT'+CRLF, AStream);

    a1 := 1; b1 := 0; c1 := 0; d1 := 1;
    if Degrees <> 0.0 then
    begin
      rad := DegToRad(-Degrees);
      SinCos(rad, c1, a1); b1 := -c1;
      d1 := a1;
    end
    else
      WriteString(FloatStr(X)+' '+FloatStr(Y)+' TD'+CRLF, AStream);

    lFC := gTTFontCache.Find(Document.Fonts[Font.FontIndex].Name);

    { set up a pen stroke color }
    lColor := TPDFColor.Command(True, Color);

    // do simulated bold/italic here
    if Assigned(lFC) then
    begin
      if Font.SimulateBold and not lFC.IsBold then
      begin
        WriteString(lColor + CRLF, AStream);
        // stroke ptSize/30 outline to simulate bold
        WriteString(Format('2 Tr %s w', [FloatStr(Font.PointSize / 30)]) + CRLF, AStream);
      end;
      if Font.SimulateItalic and not lFC.IsItalic then
      begin
        // skew by 12 degrees
        a2 := 1;                 b2 := 0;
        c2 := Tan(DegToRad(12)); d2 := 1;
        // combine matrices: skew x rotate (skew first, then rotate)
        a1 := a2 * a1 + b2 * c1;
        b1 := a2 * b1 + b2 * d1;
        c1 := c2 * a1 + d2 * c1;
        d1 := c2 * b1 + d2 * d1;
      end;
    end;
    // write transformation matrix (Tm)
    if (Degrees <> 0.0) or (Font.SimulateItalic and not lFC.IsItalic) then
      WriteString(Format('%s %s %s %s %s %s Tm',
        [FloatStr(a1), FloatStr(b1), FloatStr(c1), FloatStr(d1),
         FloatStr(X), FloatStr(Y)]) + CRLF, AStream);

    FString.Write(AStream);
    WriteString(' Tj'+CRLF, AStream);
    WriteString('ET'+CRLF, AStream);

    if (not Underline) and (not StrikeThrough) then
      Exit;

    // implement Underline and Strikethrough here
    if not Assigned(lFC) then
      Exit;  // we can't do anything further

    // result is in Font Units
    lWidth := lFC.TextWidth(FString.Value, Font.PointSize);
    lHeight := lFC.TextHeight(FString.Value, Font.PointSize, lDescender);
    { convert the Font Units to Millimeters. This is also because fontcache DPI (default 96) could differ from PDF DPI (72). }
    lTextWidthInMM := (lWidth * cInchToMM) / gTTFontCache.DPI;
    lTextHeightInMM := (lHeight * cInchToMM) / gTTFontCache.DPI;

    if Degrees <> 0.0 then
      // angled text
      WriteString(Format('%s %s %s %s %s %s cm', [FloatStr(a1), FloatStr(b1), FloatStr(c1), FloatStr(d1), FloatStr(X), FloatStr(Y)]) + CRLF, AStream)
    else
      // horizontal text
      WriteString(Format('1 0 0 1 %s %s cm', [FloatStr(X), FloatStr(Y)]) + CRLF, AStream);

    with lFC.FontData do
    begin
      { line segment is relative to matrix translation coordinate, set above }
      if Underline then
      begin
        // fallback default values
        lUnderlinePos := PDFTomm(-1.5);
        lUnderlineSize := lTextHeightInMM / 12;
        // use font metrics, if present
        if PostScript.UnderlinePosition <> 0 then
          lUnderlinePos := FontUnitsTomm(PostScript.UnderlinePosition, Font.PointSize, Head.UnitsPerEm);
        if PostScript.underlineThickness <> 0 then
          lUnderlineSize := FontUnitsTomm(PostScript.underlineThickness, Font.PointSize, Head.UnitsPerEm);

        lLineWidth := FloatStr(mmToPDF(lUnderlineSize)) + ' w ';
        WriteString(lLineWidth + lColor + CRLF, AStream);
        WriteString(Format('0 %s m %s %0:s l S', [FloatStr(mmToPDF(lUnderlinePos)), FloatStr(mmToPDF(lTextWidthInMM))]) + CRLF, AStream);
      end;
      if StrikeThrough then
      begin
        // fallback default values
        lStrikeOutPos := lTextHeightInMM / 2;
        lStrikeOutSize := lTextHeightInMM / 12;
        // use font metrics, if present
        if OS2Data.yStrikeoutPosition <> 0 then
          lStrikeOutPos := FontUnitsTomm(OS2Data.yStrikeoutPosition, Font.PointSize, Head.UnitsPerEm);
        if OS2Data.yStrikeoutSize <> 0 then
          lStrikeOutSize := FontUnitsTomm(OS2Data.yStrikeoutSize, Font.PointSize, Head.UnitsPerEm);

        lLineWidth := FloatStr(mmToPDF(lStrikeOutSize)) + ' w ';
        WriteString(lLineWidth + lColor + CRLF, AStream);
        WriteString(Format('0 %s m %s %0:s l S', [FloatStr(mmToPDF(lStrikeOutPos)), FloatStr(mmToPDF(lTextWidthInMM))]) + CRLF, AStream);
      end;
    end;
  finally
    { restore graphics state to before the translation matrix adjustment }
    WriteString('Q' + CRLF, AStream);
  end;
end;

constructor TPDFUTF8Text.Create(const ADocument: TPDFDocument; const AX, AY: TPDFFloat; const AText: UTF8String;
  const AFont: TPDFEmbeddedFont; const ADegrees: single; const AUnderline: boolean; const AStrikethrough: boolean);
begin
  inherited Create(ADocument);
  X := AX;
  Y := AY;
  Font := AFont;
  Degrees := ADegrees;
  Underline := AUnderline;
  if Assigned(AFont) and Assigned(AFont.Page) then
    Color := AFont.Page.FLastFontColor;
  StrikeThrough := AStrikeThrough;
  FString := ADocument.CreateUTF8String(AText, AFont.FontIndex);
end;

destructor TPDFUTF8Text.Destroy;
begin
  FreeAndNil(FString);
  inherited Destroy;
end;

{ TPDFUTF16Text }

procedure TPDFUTF16Text.Write(const AStream: TStream);
var
  t1, t2, t3: string;
  rad, rads, radc: single;
  lFC: TFPFontCacheItem;
  lWidth: single;
  lTextWidthInMM: single;
  lHeight: single;
  lTextHeightInMM: single;
  lColor: string;
  lLineWidth: string;
  lDescender: single;
  lUnderlinePos, lUnderlineSize, lStrikeOutPos, lStrikeOutSize: Single;
  a1, b1, c1, d1, a2, b2, c2, d2: Single;
  v : UTF8String;
  
begin
  inherited Write(AStream);
  WriteString('q' + CRLF, AStream);
  try
    WriteString('BT'+CRLF, AStream);

    a1 := 1; b1 := 0; c1 := 0; d1 := 1;
    if Degrees <> 0.0 then
    begin
      rad := DegToRad(-Degrees);
      SinCos(rad, c1, a1); b1 := -c1;
      d1 := a1;
    end
    else
      WriteString(FloatStr(X)+' '+FloatStr(Y)+' TD'+CRLF, AStream);

    lFC := gTTFontCache.Find(Document.Fonts[Font.FontIndex].Name);

    { set up a pen stroke color }
    lColor := TPDFColor.Command(True, Color);

    // do simulated bold/italic here
    if Assigned(lFC) then
    begin
      if Font.SimulateBold and not lFC.IsBold then
      begin
        WriteString(lColor + CRLF, AStream);
        // stroke ptSize/30 outline to simulate bold
        WriteString(Format('2 Tr %s w', [FloatStr(Font.PointSize / 30)]) + CRLF, AStream);
      end;
      if Font.SimulateItalic and not lFC.IsItalic then
      begin
        // skew by 12 degrees
        a2 := 1;                 b2 := 0;
        c2 := Tan(DegToRad(12)); d2 := 1;
        // combine matrices: skew x rotate (skew first, then rotate)
        a1 := a2 * a1 + b2 * c1;
        b1 := a2 * b1 + b2 * d1;
        c1 := c2 * a1 + d2 * c1;
        d1 := c2 * b1 + d2 * d1;
      end;
    end;
    // write transformation matrix (Tm)
    if (Degrees <> 0.0) or (Font.SimulateItalic and not lFC.IsItalic) then
      WriteString(Format('%s %s %s %s %s %s Tm',
        [FloatStr(a1), FloatStr(b1), FloatStr(c1), FloatStr(d1),
         FloatStr(X), FloatStr(Y)]) + CRLF, AStream);

    FString.Write(AStream);
    WriteString(' Tj'+CRLF, AStream);
    WriteString('ET'+CRLF, AStream);

    if (not Underline) and (not StrikeThrough) then
      Exit;

    // implement Underline and Strikethrough here
    if not Assigned(lFC) then
      Exit;  // we can't do anything further

    // result is in Font Units
    v:=UTF8Encode(FString.Value);
    lWidth := lFC.TextWidth(v, Font.PointSize);
    lHeight := lFC.TextHeight(v, Font.PointSize, lDescender);
    { convert the Font Units to Millimeters. This is also because fontcache DPI (default 96) could differ from PDF DPI (72). }
    lTextWidthInMM := (lWidth * cInchToMM) / gTTFontCache.DPI;
    lTextHeightInMM := (lHeight * cInchToMM) / gTTFontCache.DPI;

    if Degrees <> 0.0 then
      // angled text
      WriteString(Format('%s %s %s %s %s %s cm', [FloatStr(a1), FloatStr(b1), FloatStr(c1), FloatStr(d1), FloatStr(X), FloatStr(Y)]) + CRLF, AStream)
    else
      // horizontal text
      WriteString(Format('1 0 0 1 %s %s cm', [FloatStr(X), FloatStr(Y)]) + CRLF, AStream);

    with lFC.FontData do
    begin
      { line segment is relative to matrix translation coordinate, set above }
      if Underline then
      begin
        // fallback default values
        lUnderlinePos := PDFTomm(-1.5);
        lUnderlineSize := lTextHeightInMM / 12;
        // use font metrics, if present
        if PostScript.UnderlinePosition <> 0 then
          lUnderlinePos := FontUnitsTomm(PostScript.UnderlinePosition, Font.PointSize, Head.UnitsPerEm);
        if PostScript.underlineThickness <> 0 then
          lUnderlineSize := FontUnitsTomm(PostScript.underlineThickness, Font.PointSize, Head.UnitsPerEm);

        lLineWidth := FloatStr(mmToPDF(lUnderlineSize)) + ' w ';
        WriteString(lLineWidth + lColor + CRLF, AStream);
        WriteString(Format('0 %s m %s %0:s l S', [FloatStr(mmToPDF(lUnderlinePos)), FloatStr(mmToPDF(lTextWidthInMM))]) + CRLF, AStream);
      end;
      if StrikeThrough then
      begin
        // fallback default values
        lStrikeOutPos := lTextHeightInMM / 2;
        lStrikeOutSize := lTextHeightInMM / 12;
        // use font metrics, if present
        if OS2Data.yStrikeoutPosition <> 0 then
          lStrikeOutPos := FontUnitsTomm(OS2Data.yStrikeoutPosition, Font.PointSize, Head.UnitsPerEm);
        if OS2Data.yStrikeoutSize <> 0 then
          lStrikeOutSize := FontUnitsTomm(OS2Data.yStrikeoutSize, Font.PointSize, Head.UnitsPerEm);

        lLineWidth := FloatStr(mmToPDF(lStrikeOutSize)) + ' w ';
        WriteString(lLineWidth + lColor + CRLF, AStream);
        WriteString(Format('0 %s m %s %0:s l S', [FloatStr(mmToPDF(lStrikeOutPos)), FloatStr(mmToPDF(lTextWidthInMM))]) + CRLF, AStream);
      end;
    end;
  finally
    { restore graphics state to before the translation matrix adjustment }
    WriteString('Q' + CRLF, AStream);
  end;
end;

constructor TPDFUTF16Text.Create(const ADocument: TPDFDocument; const AX, AY: TPDFFloat; const AText: UnicodeString;
  const AFont: TPDFEmbeddedFont; const ADegrees: single; const AUnderline: boolean; const AStrikethrough: boolean);
begin
  inherited Create(ADocument);
  X := AX;
  Y := AY;
  Font := AFont;
  Degrees := ADegrees;
  Underline := AUnderline;
  if Assigned(AFont) and Assigned(AFont.Page) then
    Color := AFont.Page.FLastFontColor;
  StrikeThrough := AStrikeThrough;
  FString := ADocument.CreateUTF16String(AText, AFont.FontIndex);
end;

destructor TPDFUTF16Text.Destroy;
begin
  FreeAndNil(FString);
  inherited Destroy;
end;

{ TPDFLineSegment  }

procedure TPDFLineSegment.Write(const AStream: TStream);

begin
  SetWidth(FWidth,AStream);
  if FStroke then
    WriteString(TPDFMoveTo.Command(P1), AStream);
  WriteString(Command(P2),AStream);
  if FStroke then
    WriteString('S'+CRLF, AStream);
end;

class function TPDFLineSegment.Command(APos: TPDFCoord): String;
begin
  Result:=FloatStr(APos.X)+' '+FloatStr(APos.Y)+' l'+CRLF
end;

class function TPDFLineSegment.Command(x1, y1: TPDFFloat): String;
begin
  Result := FloatStr(x1)+' '+FloatStr(y1)+' l'+CRLF
end;

class function TPDFLineSegment.Command(APos1, APos2: TPDFCoord): String;
begin
  Result:=TPDFMoveTo.Command(APos1)+Command(APos2);
end;

constructor TPDFLineSegment.Create(const ADocument: TPDFDocument; const AWidth, X1, Y1, X2, Y2: TPDFFloat;
  const AStroke: Boolean);
begin
  inherited Create(ADocument);
  FWidth:=AWidth;
  P1.X:=X1;
  P1.Y:=Y1;
  P2.X:=X2;
  P2.Y:=Y2;
  FStroke := AStroke;
end;

{ TPDFRectangle }

procedure TPDFRectangle.Write(const AStream: TStream);
begin
  if FStroke then
    SetWidth(FWidth, AStream);
  WriteString(FloatStr(FTopLeft.X)+' '+FloatStr(FTopLeft.Y)+' '+FloatStr(FDimensions.X)+' '+FloatStr(FDimensions.Y)+' re'+CRLF, AStream);
  if FStroke and FFill then
    WriteString('b'+CRLF, AStream)
  else if FFill then
    WriteString('f'+CRLF, AStream)
  else if FStroke then
    WriteString('S'+CRLF, AStream);
  (*
  // should we default to this if no stroking or filling is required?
  else
    WriteString('n'+CRLF, AStream); // see PDF 1.3 Specification document on page 152
  *)
end;

constructor TPDFRectangle.Create(const ADocument: TPDFDocument; const APosX, APosY, AWidth, AHeight,
    ALineWidth: TPDFFloat; const AFill, AStroke: Boolean);
begin
  inherited Create(ADocument);
  FTopLeft.X := APosX;
  FTopLeft.Y := APosY;
  FDimensions.X := AWidth;
  FDimensions.Y := AHeight;
  FWidth := ALineWidth;
  FFill := AFill;
  FStroke := AStroke;
end;

{ TPDFRoundedRectangle }

procedure TPDFRoundedRectangle.Write(const AStream: TStream);
var
  c: TPDFFloat;
  x1, y1, x2, y2: TPDFFloat;
begin
  if FStroke then
    SetWidth(FWidth, AStream);

  // bottom left
  x1 := FBottomLeft.X;
  y1 := FBottomLeft.Y;

  // top right
  x2 := FBottomLeft.X + FDimensions.X;
  y2 := FBottomLeft.Y + FDimensions.Y;

  // radius
  c := FRadius;

  // Starting point is bottom left, then drawing anti-clockwise
  WriteString(TPDFMoveTo.Command(x1+c, y1), AStream);
  WriteString(TPDFLineSegment.Command(x2-c, y1), AStream);

  WriteString(TPDFCurveC.Command(x2-c+BEZIER*c, y1,   x2, y1+c-BEZIER*c,   x2, y1+c), AStream);
  WriteString(TPDFLineSegment.Command(x2, y2-c), AStream);

  WriteString(TPDFCurveC.Command(x2, y2-c+BEZIER*c, x2-c+BEZIER*c, y2, x2-c, y2), AStream);
  WriteString(TPDFLineSegment.Command(x1+c, y2), AStream);

  WriteString(TPDFCurveC.Command(x1+c-BEZIER*c, y2, x1, y2-c+BEZIER*c, x1, y2-c), AStream);
  WriteString(TPDFLineSegment.Command(x1, y1+c), AStream);

  WriteString(TPDFCurveC.Command(x1, y1+c-BEZIER*c, x1+c-BEZIER*c, y1, x1+c, y1), AStream);
  WriteString('h'+CRLF, AStream);

  if FStroke and FFill then
    WriteString('b'+CRLF, AStream)
  else if FFill then
    WriteString('f'+CRLF, AStream)
  else if FStroke then
    WriteString('S'+CRLF, AStream);
end;

constructor TPDFRoundedRectangle.Create(const ADocument: TPDFDocument; const APosX, APosY, AWidth, AHeight, ARadius,
  ALineWidth: TPDFFloat; const AFill, AStroke: Boolean);
begin
  inherited Create(ADocument);
  FBottomLeft.X := APosX;
  FBottomLeft.Y := APosY;
  FDimensions.X := AWidth;
  FDimensions.Y := AHeight;
  FWidth := ALineWidth;
  FFill := AFill;
  FStroke := AStroke;
  FRadius := ARadius;
end;

{ TPDFSurface }

procedure TPDFSurface.Write(const AStream: TStream);
var
  i: integer;
begin
  WriteString(TPDFMoveTo.Command(FPoints[0].X,FPoints[0].Y),AStream);
  for i:=1 to Pred(Length(FPoints)) do
    WriteString(FloatStr( FPoints[i].X)+' '+FloatStr( FPoints[i].Y)+' l'+CRLF, AStream);
  if FClose then
    WriteString('h'+CRLF, AStream);
  if FFill then
    WriteString('f'+CRLF, AStream);
end;

constructor TPDFSurface.Create(Const ADocument : TPDFDocument; const APoints: TPDFCoordArray; AClose : Boolean; AFill : Boolean = True);
begin
  inherited Create(ADocument);
  FPoints:=APoints;
  FClose:=AClose;
  FFill:=AFill;
end;

procedure TPDFImage.Write(const AStream: TStream);
begin
  WriteString(TPDFPushGraphicsStack.Command, AStream);   // save graphics state
  WriteString(FloatStr(FSize.X)+' 0 0 '+FloatStr(FSize.Y)+' '+FloatStr( FPos.X)+' '+FloatStr( FPos.Y)+' cm'+CRLF, AStream);
  WriteString('/I'+IntToStr(FNumber)+' Do'+CRLF, AStream);
  WriteString(TPDFPopGraphicsStack.Command, AStream);   // restore graphics state
end;

constructor TPDFImage.Create(const ADocument: TPDFDocument; const ALeft, ABottom, AWidth, AHeight: TPDFFloat; ANumber: integer);
begin
  inherited Create(ADocument);
  FNumber:=ANumber;
  FPos.X:=ALeft;
  FPos.Y:=ABottom;
  FSize.X:=AWidth;
  FSize.Y:=AHeight;
end;

// Dot = linewidth; Dash = (5 x linewidth); Gap = (3 x linewidth);
procedure TPDFLineStyle.Write(const AStream: TStream);
var
  lMask: string;
  w: TPDFFloat;
begin
  w := FLineWidth;
  if FLineMask <> '' then
    lMask := FLineMask
  else
  case FStyle of
    ppsSolid:
      begin
        lMask := '';
      end;
    ppsDash:
      begin
        lMask := FloatStr(5*w) + ' ' + FloatStr(5*w);
      end;
    ppsDot:
      begin
        lMask := FloatStr(0.8*w) + ' ' + FloatStr(4*w)
      end;
    ppsDashDot:
      begin
        lMask := FloatStr(5*w) + ' ' + FloatStr(3*w) + ' ' + FloatStr(0.8*w) + ' ' + FloatStr(3*w)
      end;
    ppsDashDotDot:
      begin
        lMask := FloatStr(5*w) + ' ' + FloatStr(3*w) + ' ' + FloatStr(0.8*w) + ' ' + FloatStr(3*w) + ' ' + FloatStr(0.8*w) + ' ' + FloatStr(3*w)
      end;
  end;
  WriteString(Format('[%s] %d d'+CRLF,[lMask, FPhase]), AStream);
end;

constructor TPDFLineStyle.Create(const ADocument: TPDFDocument; AStyle: TPDFPenStyle; APhase: integer;
  ALineWidth: TPDFFloat);
begin
  inherited Create(ADocument);
  FStyle := AStyle;
  FPhase := APhase;
  FLineWidth := ALineWidth;
  FLineMask := '';
end;

constructor TPDFLineStyle.Create(const ADocument : TPDFDocument;
  ADashArray: TDashArray; APhase: integer; ALineWidth: TPDFFloat);
var
  i: Integer;
begin
  Create(ADocument, ppsSolid, APhase, ALineWidth);
  // custom line style
  for i := Low(ADashArray) to High(ADashArray) do
  begin
    if FLineMask <> '' then FLineMask := FLineMask + ' ';
    FLineMask := FLineMask + FloatStr(ADashArray[i] * ALineWidth);
  end;
end;

procedure TPDFCapStyle.Write(const AStream: TStream);
begin
  inherited Write(AStream);
  WriteString(IntToStr(Ord(FStyle)) + ' J' + CRLF, AStream);
end;

constructor TPDFCapStyle.Create(const ADocument: TPDFDocument;
  AStyle: TPDFLineCapStyle);
begin
  inherited Create(ADocument);
  FStyle := AStyle;
end;

procedure TPDFJoinStyle.Write(const AStream: TStream);
begin
  inherited Write(AStream);
  WriteString(IntToStr(Ord(FStyle)) + ' j' + CRLF, AStream);
end;

constructor TPDFJoinStyle.Create(const ADocument: TPDFDocument; AStyle: TPDFLineJoinStyle);
begin
  inherited Create(ADocument);
  FStyle := AStyle;
end;

procedure TPDFMiterLimit.Write(const AStream: TStream);
begin
  inherited Write(AStream);
  WriteString(FloatStr(FMiterLimit) + ' M' + CRLF, AStream);
end;

constructor TPDFMiterLimit.Create(const ADocument: TPDFDocument; AMiterLimit: TPDFFloat);
begin
  inherited Create(ADocument);
  FMiterLimit := AMiterLimit;
end;

Function ARGBGetRed(AColor : TARGBColor) : Byte;

begin
  Result:=((AColor shr 16) and $FF)
end;

Function ARGBGetGreen(AColor : TARGBColor) : Byte;

begin
  Result:=((AColor shr 8) and $FF)
end;

Function ARGBGetBlue(AColor : TARGBColor) : Byte;

begin
  Result:=AColor and $FF;
end;

Function ARGBGetAlpha(AColor : TARGBColor) : Byte;

begin
  Result:=((AColor shr 24) and $FF)
end;

procedure TPDFColor.Write(const AStream: TStream);
var
  S : String;
begin
  S:=FRed+' '+FGreen+' '+FBlue;
  if FStroke then
    S:=S+' RG'
  else
    S:=S+' rg';
  if (S<>Document.CurrentColor) then
  begin
    WriteString(S+CRLF, AStream);
    Document.CurrentColor:=S;
  end;
end;

class function TPDFColor.Command(const AStroke: boolean; const AColor: TARGBColor): string;
var
  lR, lG, lB: string;
begin
  lR := FloatStr(ARGBGetRed(AColor)/255);
  lG := FloatStr(ARGBGetGreen(AColor)/255);
  lB := FloatStr(ARGBGetBlue(AColor)/255);
  result := lR+' '+lG+' '+lB+' ';
  if AStroke then
    result := result + 'RG'
  else
    result := result + 'rg'
end;

constructor TPDFColor.Create(Const ADocument : TPDFDocument; const AStroke: Boolean; AColor: TARGBColor);
begin
  inherited Create(ADocument);
  FColor := AColor;
  FRed:=FloatStr( ARGBGetRed(AColor)/255);
  FGreen:=FloatStr( ARGBGetGreen(AColor)/255);
  FBlue:=FloatStr( ARGBGetBlue(AColor)/255);
  FStroke:=AStroke;
end;

procedure TPDFDictionaryItem.Write(const AStream: TStream);
begin
  FKey.Write(AStream);
  TPDFObject.WriteString(' ', AStream);
  FObj.Write(AStream);
  TPDFObject.WriteString(CRLF, AStream);
end;

constructor TPDFDictionaryItem.Create(Const ADocument : TPDFDocument;const AKey: string; const AValue: TPDFObject);
begin
  inherited Create(ADocument);
  FKey:=ADocument.CreateName(AKey);
  FObj:=AValue;
end;

destructor TPDFDictionaryItem.Destroy;
begin
  FreeAndNil(FKey);
  // TPDFBoolean,TPDFDictionary,TPDFInteger,TPDFName,TPDFReference,TPDFString,TPDFArray
  FreeAndNil(FObj);
  inherited;
end;

function TPDFDictionary.GetE(AIndex : Integer): TPDFDictionaryItem;
begin
  Result:=TPDFDictionaryItem(FElements[AIndex]);
end;

function TPDFDictionary.GetEC: Integer;
begin
  Result:=FElements.Count;
end;

function TPDFDictionary.GetV(AIndex : Integer): TPDFObject;
begin
  Result:=Elements[AIndex].Value;
end;

procedure TPDFDictionary.AddElement(const AKey: string; const AValue: TPDFObject);
var
  DicElement: TPDFDictionaryItem;
begin
  DicElement:=TPDFDictionaryItem.Create(Document,AKey, AValue);
  FElements.Add(DicElement);
end;

procedure TPDFDictionary.AddName(const AKey, AName: String; const AMustEscape: boolean = True);
begin
  AddElement(AKey,Document.CreateName(AName, AMustEscape));
end;

procedure TPDFDictionary.AddInteger(const AKey: String; AInteger: Integer);
begin
  AddElement(AKey,Document.CreateInteger(AInteger));
end;

procedure TPDFDictionary.AddReference(const AKey: String; AReference: Integer);
begin
  AddElement(AKey,Document.CreateReference(AReference));
end;

procedure TPDFDictionary.AddString(const AKey : string; const AString: AnsiString);
begin
  AddElement(AKey,Document.CreateString(AString));
end;

procedure TPDFDictionary.AddString(const AKey:string;const AString: UnicodeString);
begin
  AddElement(AKey,Document.CreateUTF16String(AString,-1));
end;

function TPDFDictionary.IndexOfKey(const AValue: string): integer;
var
  i: integer;
begin
  Result:=-1;
  I:=0;
  While (Result=-1) and (I<ElementCount) do
    begin
    if GetE(I).FKey.Name=AValue then
      Result:=I;
    Inc(I);
    end;
end;

procedure TPDFDictionary.Write(const AStream: TStream);
begin
  WriteDictionary(-1,AStream);
end;

procedure TPDFDictionary.WriteDictionary(const AObject: integer; const AStream: TStream);
var
  ISize,i, NumImg, NumFnt, BufSize: integer;
  Value: string;
  M, Buf : TMemoryStream;
  E : TPDFDictionaryItem;
  D : TPDFDictionary;
  aFont: TPDFFont;
begin
  if ElementCount=0 then
    WriteString('<<>>', AStream)
  else if GetE(0).FKey.Name='' then
    GetE(0).Write(AStream)  // write a charwidth array of a font
  else
  begin
    WriteString('<<'+CRLF, AStream);
    for i:=0 to ElementCount-1 do
      GetE(I).Write(AStream);
    NumImg:=-1;
    NumFnt:=-1;
    for i:=0 to ElementCount-1 do
      begin
      E:=GetE(i);
      if AObject > -1 then
        begin
          if (E.FKey.Name='Name') then
          begin
            if (TPDFObject(E.Value) is TPDFName) and (TPDFName(E.Value).Name[1]='M') then
            begin
              NumImg:=StrToInt(Copy(TPDFName(E.Value).Name, 2, Length(TPDFName(E.Value).Name) - 1));
              // write image stream length in xobject dictionary
              ISize:=Length(Document.Images[NumImg].StreamedMask);
              D:=Document.GlobalXRefs[AObject].Dict;
              D.AddInteger('Length',ISize);
              LastElement.Write(AStream);
              case Document.Images[NumImg].FCompressionMask of
                icJPEG: WriteString('/Filter /DCTDecode'+CRLF, AStream);
                icDeflate: WriteString('/Filter /FlateDecode'+CRLF, AStream);
              end;
              WriteString('>>', AStream);
              // write image stream in xobject dictionary
              Document.Images[NumImg].WriteMaskStream(AStream);
            end else
            if (TPDFObject(E.Value) is TPDFName) and (TPDFName(E.Value).Name[1]='I') then
            begin
              NumImg:=StrToInt(Copy(TPDFName(E.Value).Name, 2, Length(TPDFName(E.Value).Name) - 1));
              // write image stream length in xobject dictionary
              ISize:=Length(Document.Images[NumImg].StreamedData);
              D:=Document.GlobalXRefs[AObject].Dict;
              D.AddInteger('Length',ISize);
              LastElement.Write(AStream);
              case Document.Images[NumImg].FCompression of
                icJPEG: WriteString('/Filter /DCTDecode'+CRLF, AStream);
                icDeflate: WriteString('/Filter /FlateDecode'+CRLF, AStream);
              end;
              WriteString('>>', AStream);
              // write image stream in xobject dictionary
              Document.Images[NumImg].WriteImageStream(AStream);
            end;
          end;
          if Pos('Length1', E.FKey.Name) > 0 then
          begin
            Value:=E.FKey.Name;
            NumFnt:=StrToInt(Copy(Value, Succ(Pos(' ', Value)), Length(Value) - Pos(' ', Value)));
            aFont:=Document.Fonts[NumFnt];
            if poSubsetFont in Document.Options then
            begin

              buf := TMemoryStream.Create;
              try
                // write fontfile stream (could be compressed or not) to a temporary buffer so we can get the size
                BufSize := TPDFEmbeddedFont.WriteEmbeddedSubsetFont(Document, NumFnt, Buf);
                Buf.Position := 0;
                // write fontfile stream length in xobject dictionary
                D := Document.GlobalXRefs[AObject].Dict;
                D.AddInteger('Length', BufSize);
                LastElement.Write(AStream);
                WriteString('>>', AStream);
                // write fontfile buffer stream in xobject dictionary
                Buf.SaveToStream(AStream);
              finally
                Buf.Free;
              end;

            end
            else
            begin
              if aFont.FontStream<>nil then
              begin
                M:=aFont.FontStream;
                M.Position:=0;
              end else
                M:=TMemoryStream.Create;
              try
                if aFont.FontStream=nil then
                  m.LoadFromFile(Document.FontFiles[NumFnt]);
                Buf := TMemoryStream.Create;
                try
                  // write fontfile stream (could be compressed or not) to a temporary buffer so we can get the size
                  BufSize := TPDFEmbeddedFont.WriteEmbeddedFont(Document, M, Buf);
                  Buf.Position := 0;
                  // write fontfile stream length in xobject dictionary
                  D := Document.GlobalXRefs[AObject].Dict;
                  D.AddInteger('Length', BufSize);
                  LastElement.Write(AStream);
                  WriteString('>>', AStream);
                  // write fontfile buffer stream in xobject dictionary
                  Buf.SaveToStream(AStream);
                finally
                  Buf.Free;
                end;
              finally
                if aFont.FontStream=nil then
                  M.Free;
              end;
            end;
          end;
        end;
      end; { for i... }
    end; { if FElement.Count... }
    if (NumImg = -1) and (NumFnt = -1) then
      WriteString('>>', AStream);
end; { if/else }


function TPDFDictionary.LastElement: TPDFDictionaryItem;
begin
  if (ElementCount=0) then
    Result:=Nil
  else
    Result:=GetE(ElementCount-1);
end;

function TPDFDictionary.LastValue: TPDFObject;
Var
  DE : TPDFDictionaryItem;
begin
  DE:=LastElement;
  If Assigned(DE) then
    Result:=DE.Value
  else
    Result:=Nil;
end;

function TPDFDictionary.FindElement(const AKey: String): TPDFDictionaryItem;

Var
  I : integer;

begin
  I:=IndexOfKey(AKey);
  if I=-1 then
    Result:=Nil
  else
    Result:=GetE(I);
end;

function TPDFDictionary.FindValue(const AKey: String): TPDFObject;

Var
  DI : TPDFDictionaryItem;

begin
  DI:=FindElement(AKey);
  if Assigned(DI) then
    Result:=DI.Value
  else
    Result:=Nil;
end;

function TPDFDictionary.ElementByName(const AKey: String): TPDFDictionaryItem;
begin
  Result:=FindElement(AKey);
  If (Result=Nil) then
    Raise EPDF.CreateFmt(rsErrDictElementNotFound,[AKey]);
end;

function TPDFDictionary.ValueByName(const AKey: String): TPDFObject;
begin
  Result:=ElementByName(AKey).Value;
end;

constructor TPDFDictionary.Create(const ADocument: TPDFDocument);
begin
  inherited Create(ADocument);
  FElements:=TFPObjectList.Create;
end;

destructor TPDFDictionary.Destroy;

begin
  FreeAndNil(FElements);
  inherited;
end;

procedure TPDFXRef.Write(const AStream: TStream);
begin
  TPDFObject.WriteString(FormatPDFInt(FOffset, 10)+' '+FormatPDFInt(0, 5)+' n'+CRLF, AStream);
end;

constructor TPDFXRef.Create(Const ADocument : TPDFDocument);
begin
  inherited Create;
  FOffset:=0;
  FDict:=ADocument.CreateDictionary;
  FStream:=nil;
end;

destructor TPDFXRef.Destroy;
begin
  FreeAndNil(FDict);
  FreeAndNil(FStream);
  inherited;
end;

{ TPDFInfos }

constructor TPDFInfos.Create;
begin
  inherited Create;
  FProducer := 'fpGUI Toolkit 1.4';
  FKeywords:= '';
end;

{ TPDFFontNumBaseObject }

constructor TPDFFontNumBaseObject.Create(const ADocument: TPDFDocument; const AFontNum: integer);
begin
  inherited Create(ADocument);
  FFontNum := AFontNum;
end;

{ TPDFToUnicode }

procedure TPDFToUnicode.Write(const AStream: TStream);
var
  lst: TTextMappingList;
  i: integer;
begin
  lst := Document.Fonts[FontNum].TextMapping;

  WriteString('/CIDInit /ProcSet findresource begin'+CRLF, AStream);
  WriteString('12 dict begin'+CRLF, AStream);
  WriteString('begincmap'+CRLF, AStream);
  WriteString('/CIDSystemInfo'+CRLF, AStream);
  WriteString('<</Registry (Adobe)'+CRLF, AStream);

  if poSubsetFont in Document.Options then
    WriteString('/Ordering (UCS)'+CRLF, AStream)
  else
    WriteString('/Ordering (Identity)'+CRLF, AStream);

  WriteString('/Supplement 0'+CRLF, AStream);
  WriteString('>> def'+CRLF, AStream);

  if poSubsetFont in Document.Options then
    WriteString('/CMapName /Adobe-Identity-UCS def'+CRLF, AStream)
  else
    WriteString(Format('/CMapName /%s def', [Document.Fonts[FontNum].FTrueTypeFile.PostScriptName])+CRLF, AStream);

  WriteString('/CMapType 2 def'+CRLF, AStream);  // 2 = ToUnicode

  // ToUnicode always uses 16-bit CIDs
  WriteString('1 begincodespacerange'+CRLF, AStream);
  WriteString('<0000> <FFFF>'+CRLF, AStream);
  WriteString('endcodespacerange'+CRLF, AStream);

  if poSubsetFont in Document.Options then
  begin
    { TODO: Future Improvement - We can reduce the entries in the beginbfrange
            by actually using ranges for consecutive numbers.
            eg:
                 <0051> <0053> <006E>
              vs
                 <0051> <0051> <006E>
                 <0052> <0052> <006F>
                 <0053> <0053> <0070>
    }
    // use hex values in the output
    WriteString(Format('%d beginbfrange', [lst.Count-1])+CRLF, AStream);
    for i := 1 to lst.Count-1 do
      WriteString(Format('<%s> <%0:s> <%s>', [IntToHex(lst[i].GlyphID, 4), IntToHex(lst[i].CharID, 4)])+CRLF, AStream);
    WriteString('endbfrange'+CRLF, AStream);
  end
  else
  begin
    WriteString(Format('%d beginbfchar', [lst.Count])+CRLF, AStream);
    for i := 0 to lst.Count-1 do
      WriteString(Format('<%s> <%s>', [IntToHex(lst[i].GlyphID, 4), IntToHex(lst[i].CharID, 4)])+CRLF, AStream);
    WriteString('endbfchar'+CRLF, AStream);
  end;
  WriteString('endcmap'+CRLF, AStream);
  WriteString('CMapName currentdict /CMap defineresource pop'+CRLF, AStream);
  WriteString('end'+CRLF, AStream);
  WriteString('end'+CRLF, AStream);
end;


{ TCIDToGIDMap }

procedure TCIDToGIDMap.Write(const AStream: TStream);
var
  lst: TTextMappingList;
  i: integer;
  cid, gid: uint16;
  ba: TBytes;
  lMaxCID: integer;
begin
  lst := Document.Fonts[FontNum].TextMapping;
  lst.Sort;
  lMaxCID := lst.GetMaxGlyphID;
  SetLength(ba, (lMaxCID + 1)*2);
  // initialize array to 0's
  for i := 0 to Length(ba)-1 do
    ba[i] := 0;
  for i := 0 to lst.Count-1 do
  begin
    cid := lst[i].GlyphID;
    gid := lst[i].NewGlyphID;

    ba[2*cid] := Hi(gid); // Byte((gid shr 8) and $FF); //Hi(gid);
    ba[(2*cid)+1] := Lo(gid); //Byte(gid and $FF); //Lo(gid);
  end;

  AStream.WriteBuffer(ba[0], Length(ba));
  //WriteString(CRLF, AStream);
  SetLength(ba, 0);
end;

{ TPDFCIDSet }

{ CIDSet uses the bits of each byte for optimised storage. }
procedure TPDFCIDSet.Write(const AStream: TStream);
var
  lst: TTextMappingList;
  i: integer;
  cid, gid: uint16;
  ba: TBytes;
  mask: uint8;
  lSize: integer;
begin
  lst := Document.Fonts[FontNum].TextMapping;
  lst.Sort;
  lSize := (lst.GetMaxGlyphID div 8) + 1;
  SetLength(ba, lSize);
  for i := 0 to lst.Count-1 do
  begin
    cid := lst[i].GlyphID;
    mask := 1 shl (7 - (cid mod 8));
    if cid = 0 then
      gid := 0
    else
      gid := cid div 8;
    ba[gid] := ba[gid] or mask;
  end;
  AStream.WriteBuffer(ba[0], Length(ba));
  //WriteString(CRLF, AStream);
  SetLength(ba, 0);
end;

{ TPDFDocument }

procedure TPDFDocument.SetInfos(AValue: TPDFInfos);
begin
  if FInfos=AValue then Exit;
  FInfos.Assign(AValue);
end;

procedure TPDFDocument.SetOptions(aValue: TPDFOptions);
begin
  if FOptions=AValue then Exit;
  if (poNoEmbeddedFonts in  aValue) then
    Exclude(aValue,poSubsetFont);
  FOptions:=aValue;
end;

procedure TPDFDocument.SetLineStyles(AValue: TPDFLineStyleDefs);
begin
  if FLineStyleDefs=AValue then Exit;
  FLineStyleDefs.Assign(AValue);
end;

procedure TPDFDocument.SetFonts(AValue: TPDFFontDefs);
begin
  if FFonts=AValue then Exit;
  FFonts:=AValue;
end;

procedure TPDFDocument.SetFontFiles(AValue: TStrings);
begin
  if FFontFiles=AValue then Exit;
  FFontFiles.Assign(AValue);
end;

function TPDFDocument.GetStdFontCharWidthsArray(const AFontName: string): TPDFFontWidthArray;
begin
  case AFontName of
    'Courier':                 result := FONT_COURIER_FULL;
    'Courier-Bold':            result := FONT_COURIER_FULL;
    'Courier-Oblique':         result := FONT_COURIER_FULL;
    'Courier-BoldOblique':     result := FONT_COURIER_FULL;
    'Helvetica':               result := FONT_HELVETICA_ARIAL;
    'Helvetica-Bold':          result := FONT_HELVETICA_ARIAL_BOLD;
    'Helvetica-Oblique':       result := FONT_HELVETICA_ARIAL_ITALIC;
    'Helvetica-BoldOblique':   result := FONT_HELVETICA_ARIAL_BOLD_ITALIC;
    'Times-Roman':             result := FONT_TIMES;
    'Times-Bold':              result := FONT_TIMES_BOLD;
    'Times-Italic':            result := FONT_TIMES_ITALIC;
    'Times-BoldItalic':        result := FONT_TIMES_BOLD_ITALIC;
    'Symbol':                  result := FONT_SYMBOL;
    'ZapfDingbats':            result := FONT_ZAPFDINGBATS;
    else
      raise EPDF.CreateFmt(rsErrUnknownStdFont, [AFontName]);
  end;
end;

function TPDFDocument.GetX(AIndex : Integer): TPDFXRef;
begin
  Result:=FGlobalXRefs[Aindex] as TPDFXRef;
end;

function TPDFDocument.GetXC: Integer;
begin
  Result:=FGlobalXRefs.Count;
end;

function TPDFDocument.GetTotalAnnotsCount: integer;
var
  i, j: integer;
begin
  Result := 0;
  for i := 0 to Pages.Count-1 do
    for j := 0 to Pages[i].Annots.Count-1 do
      if Pages[i].Annots[j].FKind <> akEmpty then   // annotations never drawn are not written
        Inc(Result);
end;

function TPDFDocument.GetFontNamePrefix(const AFontNum: Integer): string;
begin
  // TODO: it must be 6 uppercase characters - no numbers!
  Result := 'GRAEA' + AnsiChar(65+AFontNum) + '+';
end;

function TPDFDocument.IndexOfGlobalXRef(const AValue: string): integer;
var
  i: integer;
  p : TPDFObject;
begin
  Result:=-1;
  I:=1;
  While (Result=-1) and (I<FGlobalXRefs.Count) do
    begin
    p:=GetX(i).Dict.Elements[0].Value;
    if (p is TPDFName) and (TPDFName(p).Name=AValue) then
      Result:=i;
    Inc(I);
    end;
end;

function TPDFDocument.FindGlobalXRef(const AName: String): TPDFXRef;

Var
  I : Integer;

begin
  I:=IndexOfGlobalXRef(AName);
  if I=-1 then
    Result:=Nil
  else
    Result:=GlobalXRefs[i];
end;

procedure TPDFDocument.WriteXRefTable(const AStream: TStream);
var
  i: integer;
begin
  if FGlobalXRefs.Count > 1 then
    for i:=1 to FGlobalXRefs.Count-1 do
      GetX(i).Write(AStream);
end;

procedure TPDFDocument.WriteObject(const AObject: integer; const AStream: TStream);
var
  M : TMemoryStream;
  MCompressed: TMemoryStream;
  X : TPDFXRef;
  d: integer;
begin
  TPDFObject.WriteString(IntToStr(AObject)+' 0 obj'+CRLF, AStream);
  X:=GlobalXRefs[AObject];
  if X.FStream = nil then
    X.Dict.WriteDictionary(AObject, AStream)
  else
  begin
    CurrentColor := '';
    CurrentWidth := '';

    M := TMemoryStream.Create;
    X.FStream.Write(M);
    d := M.Size;

    if (poCompressText in Options) and not X.FStream.CompressionProhibited then
    begin
      MCompressed := TMemoryStream.Create;
      CompressStream(M, MCompressed);
      X.Dict.AddName('Filter', 'FlateDecode');
      //X.Dict.AddInteger('Length1', MCompressed.Size); //Missing 'endstream' or incorrect stream length|stream Length incorrect
      d :=  MCompressed.Size;
    end;
    X.Dict.AddInteger('Length', d);

    X.Dict.Write(AStream);

    // write stream in contents dictionary
    CurrentColor:='';
    CurrentWidth:='';
    TPDFObject.WriteString(CRLF+'stream'+CRLF, AStream);
    if (poCompressText in Options) and not X.FStream.CompressionProhibited  then
    begin
      MCompressed.Position := 0;
      MCompressed.SaveToStream(AStream);
      MCompressed.Free;
    end
    else
    begin
      M.Position := 0;
      m.SaveToStream(AStream);
//      X.FStream.Write(AStream);
    end;

    M.Free;
    TPDFObject.WriteString(CRLF, AStream);
    TPDFObject.WriteString('endstream', AStream);
  end;
  TPDFObject.WriteString(CRLF+'endobj'+CRLF+CRLF, AStream);
end;

procedure TPDFDocument.CreateRefTable;

begin
  FGlobalXRefs:=TFPObjectList.Create;
  FGlobalXRefs.Add(CreateXRef);
end;


procedure TPDFDocument.CreateTrailer;

begin
  FTrailer:=CreateDictionary;
  Trailer.AddInteger('Size',GlobalXRefCount);
end;

function TPDFDocument.CreateCatalogEntry: integer;
var
  CDict: TPDFDictionary;
begin
  CDict:=CreateGlobalXRef.Dict;
  Trailer.AddReference('Root',GlobalXRefCount-1);
  CDict.AddName('Type','Catalog');
  CDict.AddName('PageLayout', PageLayoutNames[FPageLayout]);
  CDict.AddElement('OpenAction', CreateArray);
  Result:=GlobalXRefCount-1;
end;

procedure TPDFDocument.CreateInfoEntry(UseUTF16 : Boolean);

var
  IDict: TPDFDictionary;

  Procedure DoEntry(aName, aValue : String; NoUnicode: boolean = false);
  
  begin
    if aValue='' then exit;
    if UseUTF16 and not NoUnicode then
      IDict.AddString(aName,utf8decode(aValue))
    else
      IDict.AddString(aName,aValue);  
  end;

begin
  IDict:=CreateGlobalXRef.Dict;
  Trailer.AddReference('Info', GLobalXRefCount-1);
  (Trailer.ValueByName('Size') as TPDFInteger).Value:=GLobalXRefCount;
  DoEntry('Title',Infos.Title);
  DoEntry('Author',Infos.Author);
  DoEntry('Creator',Infos.ApplicationName);
  DoEntry('Producer',Infos.Producer);
  DoEntry('CreationDate',DateToPdfDate(Infos.CreationDate),True);
  DoEntry('Keywords',Infos.Keywords);
end;

procedure TPDFDocument.CreateMetadataEntry;
var
  lXRef: TPDFXRef;
begin
  lXRef := CreateGlobalXRef;
  lXRef.Dict.AddName('Type','Metadata');
  lXRef.Dict.AddName('Subtype', 'XML');
  lXRef.FStream := CreateStream(True);
  lXRef.FStream.AddItem(TXMPStream.Create(self));
  lXRef.FStream.CompressionProhibited := True;

  GlobalXRefs[Catalogue].Dict.AddReference('Metadata', GLobalXRefCount-1)
end;

procedure TPDFDocument.AddOutputIntent(const Subtype, OutputConditionIdentifier, Info: string; ICCProfile: TStream);
var
  OutputIntents: TPDFObject;
  OIDict: TPDFDictionary;
  OIRef: Integer;
  Profile: TPDFXRef;
begin
  OIRef := GLobalXRefCount;
  OIDict := CreateGlobalXRef.Dict;
  OIDict.AddName('Type', 'OutputIntent');
  OIDict.AddName('S', Subtype);
  OIDict.AddString('OutputConditionIdentifier', OutputConditionIdentifier);
  if Info <> '' then
    OIDict.AddString('Info', Info);
  if Assigned(ICCProfile) then begin
    Profile := CreateGlobalXRef;
    Profile.Dict.AddInteger('N', 3);
    Profile.FStream := CreateStream(True);
    Profile.FStream.AddItem(TPDFMemoryStream.Create(self, ICCProfile));
    OIDict.AddReference('DestOutputProfile', GLobalXRefCount-1);
  end;

  OutputIntents := GlobalXRefs[Catalogue].Dict.FindValue('OutputIntents');
  if not Assigned(OutputIntents) then begin
    OutputIntents := CreateArray;
    GlobalXRefs[Catalogue].Dict.AddElement('OutputIntents', OutputIntents);
  end;
  (OutputIntents as TPDFArray).AddItem(CreateReference(OIRef));
end;

{ICC v2 sRGB profile http://www.color.org/srgbprofiles.xalter
This profile is made available by the International Color Consortium, and may be copied, distributed, embedded, made,
used, and sold without restriction. Altered versions of this profile shall have the original identification and copyright
information removed and shall not be misrepresented as the original profile.}

const ICC_sRGB2014 : array [1..3024] of byte =
($00,$00,$0B,$D0,$00,$00,$00,$00,$02,$00,$00,$00,$6D,$6E,$74,$72,$52,$47,$42,$20,$58,$59,$5A,$20,$07,$DF,$00,$02,$00,$0F,$00,$00,
$00,$00,$00,$00,$61,$63,$73,$70,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$01,$00,$00,$00,$00,
$00,$00,$00,$00,$00,$00,$F6,$D6,$00,$01,$00,$00,$00,$00,$D3,$2D,$00,$00,$00,$00,$3D,$0E,$B2,$DE,$AE,$93,$97,$BE,$9B,$67,$26,$CE,
$8C,$0A,$43,$CE,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,
$00,$00,$00,$10,$64,$65,$73,$63,$00,$00,$01,$44,$00,$00,$00,$63,$62,$58,$59,$5A,$00,$00,$01,$A8,$00,$00,$00,$14,$62,$54,$52,$43,
$00,$00,$01,$BC,$00,$00,$08,$0C,$67,$54,$52,$43,$00,$00,$01,$BC,$00,$00,$08,$0C,$72,$54,$52,$43,$00,$00,$01,$BC,$00,$00,$08,$0C,
$64,$6D,$64,$64,$00,$00,$09,$C8,$00,$00,$00,$88,$67,$58,$59,$5A,$00,$00,$0A,$50,$00,$00,$00,$14,$6C,$75,$6D,$69,$00,$00,$0A,$64,
$00,$00,$00,$14,$6D,$65,$61,$73,$00,$00,$0A,$78,$00,$00,$00,$24,$62,$6B,$70,$74,$00,$00,$0A,$9C,$00,$00,$00,$14,$72,$58,$59,$5A,
$00,$00,$0A,$B0,$00,$00,$00,$14,$74,$65,$63,$68,$00,$00,$0A,$C4,$00,$00,$00,$0C,$76,$75,$65,$64,$00,$00,$0A,$D0,$00,$00,$00,$87,
$77,$74,$70,$74,$00,$00,$0B,$58,$00,$00,$00,$14,$63,$70,$72,$74,$00,$00,$0B,$6C,$00,$00,$00,$37,$63,$68,$61,$64,$00,$00,$0B,$A4,
$00,$00,$00,$2C,$64,$65,$73,$63,$00,$00,$00,$00,$00,$00,$00,$09,$73,$52,$47,$42,$32,$30,$31,$34,$00,$00,$00,$00,$00,$00,$00,$00,
$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,
$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,
$00,$00,$00,$00,$00,$00,$00,$00,$58,$59,$5A,$20,$00,$00,$00,$00,$00,$00,$24,$A0,$00,$00,$0F,$84,$00,$00,$B6,$CF,$63,$75,$72,$76,
$00,$00,$00,$00,$00,$00,$04,$00,$00,$00,$00,$05,$00,$0A,$00,$0F,$00,$14,$00,$19,$00,$1E,$00,$23,$00,$28,$00,$2D,$00,$32,$00,$37,
$00,$3B,$00,$40,$00,$45,$00,$4A,$00,$4F,$00,$54,$00,$59,$00,$5E,$00,$63,$00,$68,$00,$6D,$00,$72,$00,$77,$00,$7C,$00,$81,$00,$86,
$00,$8B,$00,$90,$00,$95,$00,$9A,$00,$9F,$00,$A4,$00,$A9,$00,$AE,$00,$B2,$00,$B7,$00,$BC,$00,$C1,$00,$C6,$00,$CB,$00,$D0,$00,$D5,
$00,$DB,$00,$E0,$00,$E5,$00,$EB,$00,$F0,$00,$F6,$00,$FB,$01,$01,$01,$07,$01,$0D,$01,$13,$01,$19,$01,$1F,$01,$25,$01,$2B,$01,$32,
$01,$38,$01,$3E,$01,$45,$01,$4C,$01,$52,$01,$59,$01,$60,$01,$67,$01,$6E,$01,$75,$01,$7C,$01,$83,$01,$8B,$01,$92,$01,$9A,$01,$A1,
$01,$A9,$01,$B1,$01,$B9,$01,$C1,$01,$C9,$01,$D1,$01,$D9,$01,$E1,$01,$E9,$01,$F2,$01,$FA,$02,$03,$02,$0C,$02,$14,$02,$1D,$02,$26,
$02,$2F,$02,$38,$02,$41,$02,$4B,$02,$54,$02,$5D,$02,$67,$02,$71,$02,$7A,$02,$84,$02,$8E,$02,$98,$02,$A2,$02,$AC,$02,$B6,$02,$C1,
$02,$CB,$02,$D5,$02,$E0,$02,$EB,$02,$F5,$03,$00,$03,$0B,$03,$16,$03,$21,$03,$2D,$03,$38,$03,$43,$03,$4F,$03,$5A,$03,$66,$03,$72,
$03,$7E,$03,$8A,$03,$96,$03,$A2,$03,$AE,$03,$BA,$03,$C7,$03,$D3,$03,$E0,$03,$EC,$03,$F9,$04,$06,$04,$13,$04,$20,$04,$2D,$04,$3B,
$04,$48,$04,$55,$04,$63,$04,$71,$04,$7E,$04,$8C,$04,$9A,$04,$A8,$04,$B6,$04,$C4,$04,$D3,$04,$E1,$04,$F0,$04,$FE,$05,$0D,$05,$1C,
$05,$2B,$05,$3A,$05,$49,$05,$58,$05,$67,$05,$77,$05,$86,$05,$96,$05,$A6,$05,$B5,$05,$C5,$05,$D5,$05,$E5,$05,$F6,$06,$06,$06,$16,
$06,$27,$06,$37,$06,$48,$06,$59,$06,$6A,$06,$7B,$06,$8C,$06,$9D,$06,$AF,$06,$C0,$06,$D1,$06,$E3,$06,$F5,$07,$07,$07,$19,$07,$2B,
$07,$3D,$07,$4F,$07,$61,$07,$74,$07,$86,$07,$99,$07,$AC,$07,$BF,$07,$D2,$07,$E5,$07,$F8,$08,$0B,$08,$1F,$08,$32,$08,$46,$08,$5A,
$08,$6E,$08,$82,$08,$96,$08,$AA,$08,$BE,$08,$D2,$08,$E7,$08,$FB,$09,$10,$09,$25,$09,$3A,$09,$4F,$09,$64,$09,$79,$09,$8F,$09,$A4,
$09,$BA,$09,$CF,$09,$E5,$09,$FB,$0A,$11,$0A,$27,$0A,$3D,$0A,$54,$0A,$6A,$0A,$81,$0A,$98,$0A,$AE,$0A,$C5,$0A,$DC,$0A,$F3,$0B,$0B,
$0B,$22,$0B,$39,$0B,$51,$0B,$69,$0B,$80,$0B,$98,$0B,$B0,$0B,$C8,$0B,$E1,$0B,$F9,$0C,$12,$0C,$2A,$0C,$43,$0C,$5C,$0C,$75,$0C,$8E,
$0C,$A7,$0C,$C0,$0C,$D9,$0C,$F3,$0D,$0D,$0D,$26,$0D,$40,$0D,$5A,$0D,$74,$0D,$8E,$0D,$A9,$0D,$C3,$0D,$DE,$0D,$F8,$0E,$13,$0E,$2E,
$0E,$49,$0E,$64,$0E,$7F,$0E,$9B,$0E,$B6,$0E,$D2,$0E,$EE,$0F,$09,$0F,$25,$0F,$41,$0F,$5E,$0F,$7A,$0F,$96,$0F,$B3,$0F,$CF,$0F,$EC,
$10,$09,$10,$26,$10,$43,$10,$61,$10,$7E,$10,$9B,$10,$B9,$10,$D7,$10,$F5,$11,$13,$11,$31,$11,$4F,$11,$6D,$11,$8C,$11,$AA,$11,$C9,
$11,$E8,$12,$07,$12,$26,$12,$45,$12,$64,$12,$84,$12,$A3,$12,$C3,$12,$E3,$13,$03,$13,$23,$13,$43,$13,$63,$13,$83,$13,$A4,$13,$C5,
$13,$E5,$14,$06,$14,$27,$14,$49,$14,$6A,$14,$8B,$14,$AD,$14,$CE,$14,$F0,$15,$12,$15,$34,$15,$56,$15,$78,$15,$9B,$15,$BD,$15,$E0,
$16,$03,$16,$26,$16,$49,$16,$6C,$16,$8F,$16,$B2,$16,$D6,$16,$FA,$17,$1D,$17,$41,$17,$65,$17,$89,$17,$AE,$17,$D2,$17,$F7,$18,$1B,
$18,$40,$18,$65,$18,$8A,$18,$AF,$18,$D5,$18,$FA,$19,$20,$19,$45,$19,$6B,$19,$91,$19,$B7,$19,$DD,$1A,$04,$1A,$2A,$1A,$51,$1A,$77,
$1A,$9E,$1A,$C5,$1A,$EC,$1B,$14,$1B,$3B,$1B,$63,$1B,$8A,$1B,$B2,$1B,$DA,$1C,$02,$1C,$2A,$1C,$52,$1C,$7B,$1C,$A3,$1C,$CC,$1C,$F5,
$1D,$1E,$1D,$47,$1D,$70,$1D,$99,$1D,$C3,$1D,$EC,$1E,$16,$1E,$40,$1E,$6A,$1E,$94,$1E,$BE,$1E,$E9,$1F,$13,$1F,$3E,$1F,$69,$1F,$94,
$1F,$BF,$1F,$EA,$20,$15,$20,$41,$20,$6C,$20,$98,$20,$C4,$20,$F0,$21,$1C,$21,$48,$21,$75,$21,$A1,$21,$CE,$21,$FB,$22,$27,$22,$55,
$22,$82,$22,$AF,$22,$DD,$23,$0A,$23,$38,$23,$66,$23,$94,$23,$C2,$23,$F0,$24,$1F,$24,$4D,$24,$7C,$24,$AB,$24,$DA,$25,$09,$25,$38,
$25,$68,$25,$97,$25,$C7,$25,$F7,$26,$27,$26,$57,$26,$87,$26,$B7,$26,$E8,$27,$18,$27,$49,$27,$7A,$27,$AB,$27,$DC,$28,$0D,$28,$3F,
$28,$71,$28,$A2,$28,$D4,$29,$06,$29,$38,$29,$6B,$29,$9D,$29,$D0,$2A,$02,$2A,$35,$2A,$68,$2A,$9B,$2A,$CF,$2B,$02,$2B,$36,$2B,$69,
$2B,$9D,$2B,$D1,$2C,$05,$2C,$39,$2C,$6E,$2C,$A2,$2C,$D7,$2D,$0C,$2D,$41,$2D,$76,$2D,$AB,$2D,$E1,$2E,$16,$2E,$4C,$2E,$82,$2E,$B7,
$2E,$EE,$2F,$24,$2F,$5A,$2F,$91,$2F,$C7,$2F,$FE,$30,$35,$30,$6C,$30,$A4,$30,$DB,$31,$12,$31,$4A,$31,$82,$31,$BA,$31,$F2,$32,$2A,
$32,$63,$32,$9B,$32,$D4,$33,$0D,$33,$46,$33,$7F,$33,$B8,$33,$F1,$34,$2B,$34,$65,$34,$9E,$34,$D8,$35,$13,$35,$4D,$35,$87,$35,$C2,
$35,$FD,$36,$37,$36,$72,$36,$AE,$36,$E9,$37,$24,$37,$60,$37,$9C,$37,$D7,$38,$14,$38,$50,$38,$8C,$38,$C8,$39,$05,$39,$42,$39,$7F,
$39,$BC,$39,$F9,$3A,$36,$3A,$74,$3A,$B2,$3A,$EF,$3B,$2D,$3B,$6B,$3B,$AA,$3B,$E8,$3C,$27,$3C,$65,$3C,$A4,$3C,$E3,$3D,$22,$3D,$61,
$3D,$A1,$3D,$E0,$3E,$20,$3E,$60,$3E,$A0,$3E,$E0,$3F,$21,$3F,$61,$3F,$A2,$3F,$E2,$40,$23,$40,$64,$40,$A6,$40,$E7,$41,$29,$41,$6A,
$41,$AC,$41,$EE,$42,$30,$42,$72,$42,$B5,$42,$F7,$43,$3A,$43,$7D,$43,$C0,$44,$03,$44,$47,$44,$8A,$44,$CE,$45,$12,$45,$55,$45,$9A,
$45,$DE,$46,$22,$46,$67,$46,$AB,$46,$F0,$47,$35,$47,$7B,$47,$C0,$48,$05,$48,$4B,$48,$91,$48,$D7,$49,$1D,$49,$63,$49,$A9,$49,$F0,
$4A,$37,$4A,$7D,$4A,$C4,$4B,$0C,$4B,$53,$4B,$9A,$4B,$E2,$4C,$2A,$4C,$72,$4C,$BA,$4D,$02,$4D,$4A,$4D,$93,$4D,$DC,$4E,$25,$4E,$6E,
$4E,$B7,$4F,$00,$4F,$49,$4F,$93,$4F,$DD,$50,$27,$50,$71,$50,$BB,$51,$06,$51,$50,$51,$9B,$51,$E6,$52,$31,$52,$7C,$52,$C7,$53,$13,
$53,$5F,$53,$AA,$53,$F6,$54,$42,$54,$8F,$54,$DB,$55,$28,$55,$75,$55,$C2,$56,$0F,$56,$5C,$56,$A9,$56,$F7,$57,$44,$57,$92,$57,$E0,
$58,$2F,$58,$7D,$58,$CB,$59,$1A,$59,$69,$59,$B8,$5A,$07,$5A,$56,$5A,$A6,$5A,$F5,$5B,$45,$5B,$95,$5B,$E5,$5C,$35,$5C,$86,$5C,$D6,
$5D,$27,$5D,$78,$5D,$C9,$5E,$1A,$5E,$6C,$5E,$BD,$5F,$0F,$5F,$61,$5F,$B3,$60,$05,$60,$57,$60,$AA,$60,$FC,$61,$4F,$61,$A2,$61,$F5,
$62,$49,$62,$9C,$62,$F0,$63,$43,$63,$97,$63,$EB,$64,$40,$64,$94,$64,$E9,$65,$3D,$65,$92,$65,$E7,$66,$3D,$66,$92,$66,$E8,$67,$3D,
$67,$93,$67,$E9,$68,$3F,$68,$96,$68,$EC,$69,$43,$69,$9A,$69,$F1,$6A,$48,$6A,$9F,$6A,$F7,$6B,$4F,$6B,$A7,$6B,$FF,$6C,$57,$6C,$AF,
$6D,$08,$6D,$60,$6D,$B9,$6E,$12,$6E,$6B,$6E,$C4,$6F,$1E,$6F,$78,$6F,$D1,$70,$2B,$70,$86,$70,$E0,$71,$3A,$71,$95,$71,$F0,$72,$4B,
$72,$A6,$73,$01,$73,$5D,$73,$B8,$74,$14,$74,$70,$74,$CC,$75,$28,$75,$85,$75,$E1,$76,$3E,$76,$9B,$76,$F8,$77,$56,$77,$B3,$78,$11,
$78,$6E,$78,$CC,$79,$2A,$79,$89,$79,$E7,$7A,$46,$7A,$A5,$7B,$04,$7B,$63,$7B,$C2,$7C,$21,$7C,$81,$7C,$E1,$7D,$41,$7D,$A1,$7E,$01,
$7E,$62,$7E,$C2,$7F,$23,$7F,$84,$7F,$E5,$80,$47,$80,$A8,$81,$0A,$81,$6B,$81,$CD,$82,$30,$82,$92,$82,$F4,$83,$57,$83,$BA,$84,$1D,
$84,$80,$84,$E3,$85,$47,$85,$AB,$86,$0E,$86,$72,$86,$D7,$87,$3B,$87,$9F,$88,$04,$88,$69,$88,$CE,$89,$33,$89,$99,$89,$FE,$8A,$64,
$8A,$CA,$8B,$30,$8B,$96,$8B,$FC,$8C,$63,$8C,$CA,$8D,$31,$8D,$98,$8D,$FF,$8E,$66,$8E,$CE,$8F,$36,$8F,$9E,$90,$06,$90,$6E,$90,$D6,
$91,$3F,$91,$A8,$92,$11,$92,$7A,$92,$E3,$93,$4D,$93,$B6,$94,$20,$94,$8A,$94,$F4,$95,$5F,$95,$C9,$96,$34,$96,$9F,$97,$0A,$97,$75,
$97,$E0,$98,$4C,$98,$B8,$99,$24,$99,$90,$99,$FC,$9A,$68,$9A,$D5,$9B,$42,$9B,$AF,$9C,$1C,$9C,$89,$9C,$F7,$9D,$64,$9D,$D2,$9E,$40,
$9E,$AE,$9F,$1D,$9F,$8B,$9F,$FA,$A0,$69,$A0,$D8,$A1,$47,$A1,$B6,$A2,$26,$A2,$96,$A3,$06,$A3,$76,$A3,$E6,$A4,$56,$A4,$C7,$A5,$38,
$A5,$A9,$A6,$1A,$A6,$8B,$A6,$FD,$A7,$6E,$A7,$E0,$A8,$52,$A8,$C4,$A9,$37,$A9,$A9,$AA,$1C,$AA,$8F,$AB,$02,$AB,$75,$AB,$E9,$AC,$5C,
$AC,$D0,$AD,$44,$AD,$B8,$AE,$2D,$AE,$A1,$AF,$16,$AF,$8B,$B0,$00,$B0,$75,$B0,$EA,$B1,$60,$B1,$D6,$B2,$4B,$B2,$C2,$B3,$38,$B3,$AE,
$B4,$25,$B4,$9C,$B5,$13,$B5,$8A,$B6,$01,$B6,$79,$B6,$F0,$B7,$68,$B7,$E0,$B8,$59,$B8,$D1,$B9,$4A,$B9,$C2,$BA,$3B,$BA,$B5,$BB,$2E,
$BB,$A7,$BC,$21,$BC,$9B,$BD,$15,$BD,$8F,$BE,$0A,$BE,$84,$BE,$FF,$BF,$7A,$BF,$F5,$C0,$70,$C0,$EC,$C1,$67,$C1,$E3,$C2,$5F,$C2,$DB,
$C3,$58,$C3,$D4,$C4,$51,$C4,$CE,$C5,$4B,$C5,$C8,$C6,$46,$C6,$C3,$C7,$41,$C7,$BF,$C8,$3D,$C8,$BC,$C9,$3A,$C9,$B9,$CA,$38,$CA,$B7,
$CB,$36,$CB,$B6,$CC,$35,$CC,$B5,$CD,$35,$CD,$B5,$CE,$36,$CE,$B6,$CF,$37,$CF,$B8,$D0,$39,$D0,$BA,$D1,$3C,$D1,$BE,$D2,$3F,$D2,$C1,
$D3,$44,$D3,$C6,$D4,$49,$D4,$CB,$D5,$4E,$D5,$D1,$D6,$55,$D6,$D8,$D7,$5C,$D7,$E0,$D8,$64,$D8,$E8,$D9,$6C,$D9,$F1,$DA,$76,$DA,$FB,
$DB,$80,$DC,$05,$DC,$8A,$DD,$10,$DD,$96,$DE,$1C,$DE,$A2,$DF,$29,$DF,$AF,$E0,$36,$E0,$BD,$E1,$44,$E1,$CC,$E2,$53,$E2,$DB,$E3,$63,
$E3,$EB,$E4,$73,$E4,$FC,$E5,$84,$E6,$0D,$E6,$96,$E7,$1F,$E7,$A9,$E8,$32,$E8,$BC,$E9,$46,$E9,$D0,$EA,$5B,$EA,$E5,$EB,$70,$EB,$FB,
$EC,$86,$ED,$11,$ED,$9C,$EE,$28,$EE,$B4,$EF,$40,$EF,$CC,$F0,$58,$F0,$E5,$F1,$72,$F1,$FF,$F2,$8C,$F3,$19,$F3,$A7,$F4,$34,$F4,$C2,
$F5,$50,$F5,$DE,$F6,$6D,$F6,$FB,$F7,$8A,$F8,$19,$F8,$A8,$F9,$38,$F9,$C7,$FA,$57,$FA,$E7,$FB,$77,$FC,$07,$FC,$98,$FD,$29,$FD,$BA,
$FE,$4B,$FE,$DC,$FF,$6D,$FF,$FF,$64,$65,$73,$63,$00,$00,$00,$00,$00,$00,$00,$2E,$49,$45,$43,$20,$36,$31,$39,$36,$36,$2D,$32,$2D,
$31,$20,$44,$65,$66,$61,$75,$6C,$74,$20,$52,$47,$42,$20,$43,$6F,$6C,$6F,$75,$72,$20,$53,$70,$61,$63,$65,$20,$2D,$20,$73,$52,$47,
$42,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,
$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,
$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$58,$59,$5A,$20,$00,$00,$00,$00,$00,$00,$62,$99,$00,$00,$B7,$85,
$00,$00,$18,$DA,$58,$59,$5A,$20,$00,$00,$00,$00,$00,$00,$00,$00,$00,$50,$00,$00,$00,$00,$00,$00,$6D,$65,$61,$73,$00,$00,$00,$00,
$00,$00,$00,$01,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$02,$58,$59,$5A,$20,
$00,$00,$00,$00,$00,$00,$00,$9E,$00,$00,$00,$A4,$00,$00,$00,$87,$58,$59,$5A,$20,$00,$00,$00,$00,$00,$00,$6F,$A2,$00,$00,$38,$F5,
$00,$00,$03,$90,$73,$69,$67,$20,$00,$00,$00,$00,$43,$52,$54,$20,$64,$65,$73,$63,$00,$00,$00,$00,$00,$00,$00,$2D,$52,$65,$66,$65,
$72,$65,$6E,$63,$65,$20,$56,$69,$65,$77,$69,$6E,$67,$20,$43,$6F,$6E,$64,$69,$74,$69,$6F,$6E,$20,$69,$6E,$20,$49,$45,$43,$20,$36,
$31,$39,$36,$36,$2D,$32,$2D,$31,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,
$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,
$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$58,$59,$5A,$20,$00,$00,$00,$00,
$00,$00,$F6,$D6,$00,$01,$00,$00,$00,$00,$D3,$2D,$74,$65,$78,$74,$00,$00,$00,$00,$43,$6F,$70,$79,$72,$69,$67,$68,$74,$20,$49,$6E,
$74,$65,$72,$6E,$61,$74,$69,$6F,$6E,$61,$6C,$20,$43,$6F,$6C,$6F,$72,$20,$43,$6F,$6E,$73,$6F,$72,$74,$69,$75,$6D,$2C,$20,$32,$30,
$31,$35,$00,$00,$73,$66,$33,$32,$00,$00,$00,$00,$00,$01,$0C,$44,$00,$00,$05,$DF,$FF,$FF,$F3,$26,$00,$00,$07,$94,$00,$00,$FD,$8F,
$FF,$FF,$FB,$A1,$FF,$FF,$FD,$A2,$00,$00,$03,$DB,$00,$00,$C0,$75);

procedure TPDFDocument.AddPDFA1sRGBOutputIntent;
var
  st: TMemoryStream;
begin
  st := TMemoryStream.Create;
  try
    st.SetSize(High(ICC_sRGB2014));
    st.Write(ICC_sRGB2014[1], High(ICC_sRGB2014));
    AddOutputIntent('GTS_PDFA1', 'Custom', 'sRGB', st); //GTS_PDFA1 required for PDF/A
  finally
    st.Free;
  end;
end;

procedure TPDFDocument.CreateTrailerID;
var
  s: string;
  ID: TPDFArray;
begin
  s := DateToPdfDate(Now) + IntToStr(GLobalXRefCount) +
    Infos.Title + Infos.Author + Infos.ApplicationName + Infos.Producer + DateToPdfDate(Infos.CreationDate);
  s := MD5Print(MD5String(s));
  ID := CreateArray;
  ID.AddItem(TPDFRawHexString.Create(Self, s));
  ID.AddItem(TPDFRawHexString.Create(Self, s));
  Trailer.AddElement('ID', ID);
end;

procedure TPDFDocument.CreatePreferencesEntry;

var
  VDict: TPDFDictionary;

begin
  VDict:=CreateGlobalXRef.Dict;
  VDict.AddName('Type', 'ViewerPreferences');
  VDict.AddElement('FitWindow', CreateBoolean(True));
  VDict:=GlobalXRefByName('Catalog').Dict;
  VDict.AddReference('ViewerPreferences',GLobalXRefCount-1);
end;

function TPDFDocument.CreatePagesEntry(Parent: integer): integer;

var
  EDict,ADict: TPDFDictionary;

begin
  EDict:=CreateGlobalXRef.Dict;
  Result:=GLobalXRefCount-1;
  EDict.AddName('Type','Pages');
  EDict.AddElement('Kids',CreateArray);
  EDict.AddInteger('Count',0);
  if Parent=0 then
    GlobalXRefByName('Catalog').Dict.AddReference('Pages',Result)
  else
    begin
    EDict.AddReference('Parent',Parent);
    ADict:=GlobalXRefs[Parent].Dict;
    (ADict.ValueByName('Count') as TPDFInteger).Inc;
    (ADict.ValueByName('Kids') as TPDFArray).AddItem(CreateReference(Result));
    end;
end;

function TPDFDocument.CreatePageEntry(Parent, PageNum: integer): integer;
var
  PDict,ADict: TPDFDictionary;
  Arr : TPDFArray;
  PP : TPDFPage;
  PageXRefNum: integer;
begin
  // add xref entry
  PP:=Pages[PageNum];
  PDict:=CreateGlobalXRef.Dict;
  PageXRefNum:=GlobalXRefCount-1; // the page dict's own object number, captured
                                   // now: CreateAnnotEntries below creates one
                                   // extra xref object per link annotation on
                                   // this page, which would otherwise shift
                                   // GlobalXRefCount-1 away from the page itself

  PDict.AddName('Type','Page');
  PDict.AddReference('Parent',Parent);
  ADict:=GlobalXRefs[Parent].Dict;
  (ADict.ValueByName('Count') as TPDFInteger).Inc;
  (ADict.ValueByName('Kids') as TPDFArray).AddItem(CreateReference(PageXRefNum));
  Arr:=CreateArray;
  Arr.AddItem(CreateInteger(0));
  Arr.AddItem(CreateInteger(0));
  Arr.AddItem(CreateFloat(PP.Paper.W));
  Arr.AddItem(CreateFloat(PP.Paper.H));
  PDict.AddElement('MediaBox',Arr);

  CreateAnnotEntries(PageNum, PDict);
  ADict:=CreateDictionary;
  PDict.AddElement('Resources',ADict);
  Arr:=CreateArray; // procset
  ADict.AddElement('ProcSet',Arr);
  Arr.AddItem(CreateName('PDF'));
  Arr.AddItem(CreateName('Text'));
  Arr.AddItem(CreateName('ImageC'));
  if (Fonts.Count>0) then
    ADict.AddElement('Font',CreateDictionary);
  if PP.HasImages then
    ADict.AddElement('XObject', CreateDictionary);

  Result:=PageXRefNum;
end;

function TPDFDocument.CreateOutlines: integer;
var
  ODict: TPDFDictionary;

begin
  ODict:=CreateGlobalXRef.Dict;
  ODict.AddName('Type','Outlines');
  ODict.AddInteger('Count',0);
  Result:=GLobalXRefCount-1;
end;

function TPDFDocument.CreateOutlineEntry(Parent, SectNo, PageNo: integer; const ATitle: string): integer;
var
  ODict: TPDFDictionary;
  S: String;

begin
  ODict:=CreateGlobalXRef.Dict;
  S:=ATitle;
  if (S='') then
    S:='Section '+IntToStr(SectNo);
  if (PageNo>-1) then
    S:=S+' Page '+IntToStr(PageNo);
  ODict.AddString('Title',S);
  ODict.AddReference('Parent',Parent);
  ODict.AddInteger('Count',0);
  ODict.AddElement('Dest', CreateArray);
  Result:=GLobalXRefCount-1;
end;


function TPDFDocument.CreateOutlineItems(AParent: integer; AItems: TPDFOutlineItems): integer;

var
  lRefs: array of Integer;
  I, lPageRef, lChildCount: Integer;
  lItem: TPDFOutlineItem;
  lDict: TPDFDictionary;
  lDest: TPDFArray;
  lPage: TPDFPage;
  lTop: TPDFFloat;
  lPt: TPDFCoord;

begin
  Result:=0;
  SetLength(lRefs,AItems.Count);
  for I:=0 to AItems.Count-1 do
    begin
    lItem:=AItems[I];
    lDict:=CreateGlobalXRef.Dict;
    lRefs[I]:=GlobalXRefCount-1;
    lDict.AddString('Title',UTF8Decode(lItem.Title));
    lDict.AddReference('Parent',AParent);
    lPageRef:=PageXRefOf(lItem.PageIndex);
    if lPageRef>=0 then
      begin
      lPage:=Pages[lItem.PageIndex];
      lTop:=lPage.Paper.H;
      if lItem.Top>=0 then
        begin
        lPt.X:=0;
        lPt.Y:=lItem.Top;
        lPage.DoUnitConversion(lPt);
        lTop:=lTop-lPt.Y;
        end;
      lDest:=CreateArray;
      lDest.AddItem(CreateReference(lPageRef));
      lDest.AddItem(CreateName('XYZ',False));
      lDest.AddItem(CreateInteger(0));
      lDest.AddItem(CreateFloat(lTop));
      lDest.AddItem(CreateInteger(0));
      lDict.AddElement('Dest',lDest);
      end;
    end;
  if Length(lRefs)=0 then
    exit;
  GlobalXRefs[AParent].Dict.AddReference('First',lRefs[0]);
  GlobalXRefs[AParent].Dict.AddReference('Last',lRefs[High(lRefs)]);
  for I:=0 to AItems.Count-1 do
    begin
    lItem:=AItems[I];
    lDict:=GlobalXRefs[lRefs[I]].Dict;
    if I>0 then
      lDict.AddReference('Prev',lRefs[I-1]);
    if I<High(lRefs) then
      lDict.AddReference('Next',lRefs[I+1]);
    Inc(Result);
    if lItem.Items.Count>0 then
      begin
      lChildCount:=CreateOutlineItems(lRefs[I],lItem.Items);
      if lItem.Expanded then
        begin
        lDict.AddInteger('Count',lChildCount);
        Inc(Result,lChildCount);
        end
      else
        lDict.AddInteger('Count',-lChildCount);
      end;
    end;
end;


procedure TPDFDocument.AddFontNameToPages(const AName: String; ANum: Integer);

Var
  i: integer;
  ADict: TPDFDictionary;

begin
  for i:=1 to GLobalXRefCount-1 do
    begin
    ADict:=GlobalXRefs[i].Dict;
    if (ADict.ElementCount>0) then
      if (ADict.Values[0] is TPDFName) and ((ADict.Values[0] as TPDFName).Name= 'Page') then
        begin
        ADict:=ADict.ValueByName('Resources') as TPDFDictionary;
        ADict:=ADict.ValueByName('Font') as TPDFDictionary;
        ADict.AddReference(AName,ANum);
        end;
    end;
end;

procedure TPDFDocument.CreateStdFont(const EmbeddedFontName: string; EmbeddedFontNum: integer);
var
  FDict: TPDFDictionary;
  N: TPDFName;
  lFontXRef: integer;
begin
  lFontXRef := GlobalXRefCount; // will be used a few lines down in AddFontNameToPages()
  // add xref entry
  FDict := CreateGlobalXRef.Dict;
  FDict.AddName('Type', 'Font');
  FDict.AddName('Subtype', 'Type1');
  FDict.AddName('Encoding', 'WinAnsiEncoding');
  FDict.AddInteger('FirstChar', 32);
  FDict.AddInteger('LastChar', 255);
  FDict.AddName('BaseFont', EmbeddedFontName);
  N := CreateName('F'+IntToStr(EmbeddedFontNum));
  FDict.AddElement('Name',N);
  // add font reference to global page dictionary
  AddFontNameToPages(N.Name, lFontXRef);

  FontFiles.Add('');
end;

function TPDFDocument.LoadFont(AFont: TPDFFont): boolean;
var
  lFName: string;
  s: string;
begin
  Result := False;
  if AFont.TextMapping<>nil then
    exit(true);

  if ExtractFilePath(AFont.FontFile) <> '' then
    // assume AFont.FontFile is the full path to the TTF file
    lFName := AFont.FontFile
  else
    // assume it's just a TTF filename
    lFName := IncludeTrailingPathDelimiter(FontDirectory)+AFont.FontFile;

  if FileExists(lFName) then
  begin
    s := LowerCase(ExtractFileExt(lFName));
    Result := (s = '.ttf') or (s = '.otf');
  end
  else
    Raise EPDF.CreateFmt(rsErrReportFontFileMissing, [lFName]);
end;

procedure TPDFDocument.CreateTTFFont(const EmbeddedFontNum: integer);
var
  FDict: TPDFDictionary;
  N: TPDFName;
  Arr: TPDFArray;
  lFontXRef: integer;
  aFilename: String;
  TTF: TTFFileInfo;
begin
  lFontXRef := GlobalXRefCount; // will be used a few lines down in AddFontNameToPages()

  // add xref entry
  FDict := CreateGlobalXRef.Dict;
  FDict.AddName('Type', 'Font');
  FDict.AddName('Subtype', 'Type0');

  if poSubsetFont in Options then
    FDict.AddName('BaseFont', GetFontNamePrefix(EmbeddedFontNum) + Fonts[EmbeddedFontNum].Name)
  else
    FDict.AddName('BaseFont', Fonts[EmbeddedFontNum].Name);

  FDict.AddName('Encoding', 'Identity-H');

  // add name element to font dictionary
  N:=CreateName('F'+IntToStr(EmbeddedFontNum));
  FDict.AddElement('Name',N);
  AddFontNameToPages(N.Name, lFontXRef);

  Arr := CreateArray;
  Arr.AddItem(TPDFReference.Create(self, GlobalXRefCount));
  FDict.AddElement('DescendantFonts', Arr);
  CreateTTFDescendantFont(EmbeddedFontNum);

  if not (poNoEmbeddedFonts in Options) then
  begin
    FDict.AddReference('ToUnicode', GlobalXRefCount);
    CreateToUnicode(EmbeddedFontNum);
  end;
  TTF:=Fonts[EmbeddedFontNum].FTrueTypeFile;
  aFilename:=TTF.Filename;
  if ExtractFilename(aFilename)='' then
  begin
    aFilename:='';
    if TTF.Bold then
      aFilename:=aFilename+'Bold';
    if TTF.ItalicAngle<>0 then
      aFilename:=aFilename+'Italic';
    if aFilename='' then
      aFilename:='Regular';
    aFilename:=TTF.FamilyName+'-'+aFilename;
  end;
  FontFiles.Add(aFilename);
end;

procedure TPDFDocument.CreateTTFDescendantFont(const EmbeddedFontNum: integer);
var
  FDict: TPDFDictionary;
  Arr: TPDFArray;
begin
  // add xref entry
  FDict := CreateGlobalXRef.Dict;
  FDict.AddName('Type', 'Font');
  FDict.AddName('Subtype', 'CIDFontType2');
  if poSubsetFont in Options then
    FDict.AddName('BaseFont', GetFontNamePrefix(EmbeddedFontNum) + Fonts[EmbeddedFontNum].Name)
  else
    FDict.AddName('BaseFont', Fonts[EmbeddedFontNum].Name);

  FDict.AddReference('CIDSystemInfo', GlobalXRefCount);
  CreateTTFCIDSystemInfo;

  // add fontdescriptor reference to font dictionary
  FDict.AddReference('FontDescriptor',GlobalXRefCount);
  CreateFontDescriptor(EmbeddedFontNum);

  Arr := CreateArray;
  FDict.AddElement('W',Arr);
  Arr.AddItem(TPDFTrueTypeCharWidths.Create(self, EmbeddedFontNum));

  // TODO: Implement CIDToGIDMap here
  { It's an array of 256*256*2, loop through the CID values (from <xxx> Tj) and if
    CID matches the loop variable, then populate the 2-byte data, otherwise write
    $0 to the two bytes. Then stream the array as a PDF Reference Object and
    use compression (if defined in PDFDocument.Options. }
  if (poSubsetFont in Options) then
  begin
    FDict.AddReference('CIDToGIDMap', CreateCIDToGIDMap(EmbeddedFontNum));
  end;
end;

procedure TPDFDocument.CreateTTFCIDSystemInfo;
var
  FDict: TPDFDictionary;
begin
  FDict := CreateGlobalXRef.Dict;
  FDict.AddString('Registry', 'Adobe');
  FDict.AddString('Ordering', 'Identity');
  FDict.AddInteger('Supplement', 0);
end;

procedure TPDFDocument.CreateTp1Font(const EmbeddedFontNum: integer);
begin
  Assert(EmbeddedFontNum<>-1);
end;

procedure TPDFDocument.CreateFontDescriptor(const EmbeddedFontNum: integer);
var
  Arr: TPDFArray;
  FDict: TPDFDictionary;
begin
  FDict:=CreateGlobalXRef.Dict;
  FDict.AddName('Type', 'FontDescriptor');

  if poSubsetFont in Options then
  begin
    FDict.AddName('FontName', GetFontNamePrefix(EmbeddedFontNum) + Fonts[EmbeddedFontNum].Name);
    FDict.AddInteger('Flags', 4);
  end
  else
  begin
    FDict.AddName('FontName', Fonts[EmbeddedFontNum].Name);
    FDict.AddName('FontFamily', Fonts[EmbeddedFontNum].FTrueTypeFile.FamilyName);
    FDict.AddInteger('Flags', 32);
  end;

  FDict.AddInteger('Ascent', Fonts[EmbeddedFontNum].FTrueTypeFile.Ascender);
  FDict.AddInteger('Descent', Fonts[EmbeddedFontNum].FTrueTypeFile.Descender);
  FDict.AddInteger('CapHeight', Fonts[EmbeddedFontNum].FTrueTypeFile.CapHeight);
  Arr:=CreateArray;
  FDict.AddElement('FontBBox',Arr);
  Arr.AddIntArray(Fonts[EmbeddedFontNum].FTrueTypeFile.BBox);
  FDict.AddInteger('ItalicAngle', trunc(Fonts[EmbeddedFontNum].FTrueTypeFile.ItalicAngle));
  FDict.AddInteger('StemV', Fonts[EmbeddedFontNum].FTrueTypeFile.StemV);
  FDict.AddInteger('MissingWidth', Fonts[EmbeddedFontNum].FTrueTypeFile.MissingWidth);
  if not (poNoEmbeddedFonts in Options) then
  begin
    FDict.AddReference('FontFile2', GlobalXRefCount);
    CreateFontFileEntry(EmbeddedFontNum);

    if poSubsetFont in Options then
    begin
      // todo /CIDSet reference
      FDict.AddReference('CIDSet', GlobalXRefCount);
      CreateCIDSet(EmbeddedFontNum);
    end;
  end;
end;

procedure TPDFDocument.CreateToUnicode(const AFontNum: integer);
var
  lXRef: TPDFXRef;
begin
  lXRef := CreateGlobalXRef;
  lXRef.FStream := CreateStream(True);
  lXRef.FStream.AddItem(TPDFToUnicode.Create(self, AFontNum));
end;

procedure TPDFDocument.CreateFontFileEntry(const AFontNum: integer);
var
  FDict: TPDFDictionary;
  Len: Integer;
begin
  FDict:=CreateGlobalXRef.Dict;
  if poCompressFonts in Options then
    FDict.AddName('Filter','FlateDecode');
  if poSubsetFont in Options then
    Len := Fonts[AFontNum].SubsetFont.Size
  else
    Len := Fonts[AFontNum].FTrueTypeFile.OriginalSize;
  FDict.AddInteger('Length1 '+IntToStr(AFontNum), Len);
end;

procedure TPDFDocument.CreateCIDSet(const AFontNum: integer);
var
  lXRef: TPDFXRef;
begin
  lXRef := CreateGlobalXRef;
  lXRef.FStream := CreateStream(True);
  lXRef.FStream.AddItem(TPDFCIDSet.Create(self, AFontNum));
end;

procedure TPDFDocument.CreateImageEntry(ImgWidth, ImgHeight, NumImg: integer;
  out ImageDict: TPDFDictionary);
var
  N: TPDFName;
  ADict: TPDFDictionary;
  i: integer;
  lXRef: integer;
  curImg: TPDFImageItem;

begin
  lXRef := GlobalXRefCount; // reference to be used later

  ImageDict:=CreateGlobalXRef.Dict;
  ImageDict.AddName('Type','XObject');
  ImageDict.AddName('Subtype','Image');
  ImageDict.AddInteger('Width',ImgWidth);
  ImageDict.AddInteger('Height',ImgHeight);

  // add ColorSpace and BitsPerComponent default is DeviceRGB 8 bit
  curImg:= Images[NumImg];
  if (curImg <> nil) then
  begin
    ImageDict.AddName('ColorSpace', PDFColorSpace[curImg.FColorSpace]);
    ImageDict.AddInteger('BitsPerComponent', curImg.FBitsPerComponent);
    if curImg.Interpolate then
      ImageDict.AddElement('Interpolate', TPDFBoolean.Create(Self, True));
  end
  else
  begin
    ImageDict.AddName('ColorSpace','DeviceRGB');
    ImageDict.AddInteger('BitsPerComponent',8);
  end;

  N:=CreateName('I'+IntToStr(NumImg)); // Needed later
  ImageDict.AddElement('Name',N);

  // now find where we must add the image xref - we are looking for "Resources"
  for i := 1 to GlobalXRefCount-1 do
  begin
    ADict:=GlobalXRefs[i].Dict;
    if ADict.ElementCount > 0 then
    begin
      if (ADict.Values[0] is TPDFName) and ((ADict.Values[0] as TPDFName).Name='Page') then
      begin
        ADict:=ADict.ValueByName('Resources') as TPDFDictionary;
        ADict:=TPDFDictionary(ADict.FindValue('XObject'));
        if Assigned(ADict) then
        begin
          ADict.AddReference(N.Name, lXRef);
        end;
      end;
    end;
  end;
end;

procedure TPDFDocument.CreateImageMaskEntry(ImgWidth, ImgHeight,
  NumImg: integer; ImageDict: TPDFDictionary);
var
  N: TPDFName;
  MDict: TPDFDictionary;
  lXRef: integer;
begin
  lXRef := GlobalXRefCount; // reference to be used later

  MDict:=CreateGlobalXRef.Dict;
  MDict.AddName('Type','XObject');
  MDict.AddName('Subtype','Image');
  MDict.AddInteger('Width',ImgWidth);
  MDict.AddInteger('Height',ImgHeight);
  MDict.AddName('ColorSpace','DeviceGray');
  MDict.AddInteger('BitsPerComponent',8);
  N:=CreateName('M'+IntToStr(NumImg)); // Needed later
  MDict.AddElement('Name',N);
  ImageDict.AddReference('SMask', lXRef);
end;

procedure TPDFDocument.RecordPageXRef(const APageIndex, AXRefNum: Integer);
begin
  if APageIndex < 0 then
    Exit;
  if (APageIndex >= Length(FPageXRefs)) then
    SetLength(FPageXRefs, APageIndex + 1);
  FPageXRefs[APageIndex] := AXRefNum;
end;

function TPDFDocument.PageXRefOf(const APageIndex: Integer): Integer;
begin
  Result := -1;
  if (APageIndex >= 0) and (APageIndex < Length(FPageXRefs)) then
    Result := FPageXRefs[APageIndex];
end;

procedure TPDFDocument.AddPendingGoToDest(const AArr: TPDFArray; const APageIndex: Integer);
var
  L: Integer;
begin
  L := Length(FPendingDestArrays);
  SetLength(FPendingDestArrays, L + 1);
  SetLength(FPendingDestPageIdx, L + 1);
  FPendingDestArrays[L] := AArr;
  FPendingDestPageIdx[L] := APageIndex;
end;

procedure TPDFDocument.ResolvePendingGoToDestinations;
var
  i, lXRef: Integer;
  lTop: TPDFFloat;
  Arr: TPDFArray;
begin
  for i := 0 to Length(FPendingDestArrays) - 1 do
  begin
    Arr := FPendingDestArrays[i];
    lXRef := PageXRefOf(FPendingDestPageIdx[i]);
    if lXRef < 0 then
      Continue; // target page index was never created; leave Dest array empty rather than crash
    lTop := Pages[FPendingDestPageIdx[i]].Paper.H;
    Arr.AddItem(CreateReference(lXRef));
    Arr.AddItem(CreateName('XYZ', False));
    Arr.AddItem(CreateInteger(0));
    Arr.AddItem(CreateFloat(lTop));
    Arr.AddItem(CreateInteger(0));
  end;
  SetLength(FPendingDestArrays, 0);
  SetLength(FPendingDestPageIdx, 0);
end;

function TPDFDocument.CreateAnnotEntry(const APageNum, AnnotNum: integer): integer;
var
  lDict, ADict: TPDFDictionary;
  an: TPDFAnnot;
  ar: TPDFArray;
  lXRef: TPDFXRef;
  s: string;
begin
  an := Pages[APageNum].Annots[AnnotNum];
  if an.FKind <> akLink then
  begin
    Result := CreateFormFieldEntry(APageNum, AnnotNum);
    Exit;
  end;
  lXRef := CreateGlobalXRef;
  lDict := lXRef.Dict;
  lDict.AddName('Type', 'Annot');
  lDict.AddName('Subtype', 'Link');
  { Invert link on click - PDF 1.3 spec pg.410. It is the default value, but
    some PDF viewers don't apply that if not explicity specified. }
  lDict.AddName('H', 'I');

  { Border array consists of 3 or 4 values. The first three elements describe
    the horizontal corner radius, the vertical corner radius and the border
    width. A 0 border width means no border is drawn. The optional 4th element
    is an array defining a dash pattern. For example:  /Border [16 16 2 [2 1]] }
  ar := CreateArray;
  lDict.AddElement('Border', ar);
  if an.FBorder then
    s := '1'
  else
    s := '0';
  ar.AddFreeFormArrayValues('0 0 ' + s);

  ar := CreateArray;
  lDict.AddElement('Rect', ar);
  s := ar.FloatStr(an.FLeft);
  s := s + ' ' + ar.FloatStr(an.FBottom);
  s := s + ' ' + ar.FloatStr(an.FLeft + an.FWidth);
  s := s + ' ' + ar.FloatStr(an.FBottom + an.FHeight);
  ar.AddFreeFormArrayValues(s);

  ADict := CreateDictionary;
  lDict.AddElement('A', ADict);
  if an.FExternalLink then
  begin
    ADict.AddName('Type', 'Action');
    ADict.AddName('S', 'URI');
    ADict.AddString('URI', an.FURI);
  end
  else
  begin
    ADict.AddName('S', 'GoTo');
    if an.FDestMode = gdmLegacy then
      // reproduce the exact pre-fix output for strict backward compatibility:
      // writes '/D[N]' where N is the raw page index, with no page object
      // reference and no explicit view. This does not reliably work as a
      // GoTo destination on most viewers; kept only on explicit request.
      ADict.AddName('D' + Format('[%d]', [an.FDestPageIndex]), '')
    else
    begin
      ar := CreateArray;
      ADict.AddElement('D', ar);
      AddPendingGoToDest(ar, an.FDestPageIndex);
    end;
  end;

  result := GlobalXRefCount-1;
end;

function TPDFDocument.EnsureAcroForm: integer;
var
  lDict, lResDict, lFontsDict, lCatDict: TPDFDictionary;
  lFieldsArr: TPDFArray;
  lXRef: TPDFXRef;
begin
  if FAcroFormXRef <> 0 then
  begin
    Result := FAcroFormXRef;
    Exit;
  end;

  lXRef := CreateGlobalXRef;
  FAcroFormXRef := GlobalXRefCount - 1;
  lDict := lXRef.Dict;

  lFieldsArr := CreateArray;
  lDict.AddElement('Fields', lFieldsArr);
  lDict.AddString('DA', '/Helv 10 Tf 0 g');
  { No /AP streams are written: the viewer draws the fields. }
  lDict.AddElement('NeedAppearances', CreateBoolean(True));

  lResDict := CreateDictionary;
  lDict.AddElement('DR', lResDict);
  lFontsDict := CreateDictionary;
  lResDict.AddElement('Font', lFontsDict);
  { 'Helv' is the default font; the others are added by EnsureAcroFormFont. }
  EnsureAcroFormFont(affHelvetica, False, False);

  lCatDict := GlobalXRefs[Catalogue].Dict;
  lCatDict.AddReference('AcroForm', FAcroFormXRef);

  Result := FAcroFormXRef;
end;

function TPDFDocument.EnsureAcroFormFont(const AFamily: TPDFAcroFontFamily;
  const ABold, AItalic: Boolean): String;
const
  // [family, bold, italic]
  BaseNames: array[TPDFAcroFontFamily, Boolean, Boolean] of String = (
    (('Helvetica', 'Helvetica-Oblique'), ('Helvetica-Bold', 'Helvetica-BoldOblique')),
    (('Courier', 'Courier-Oblique'), ('Courier-Bold', 'Courier-BoldOblique')),
    (('Times-Roman', 'Times-Italic'), ('Times-Bold', 'Times-BoldItalic')));
  ResNames: array[TPDFAcroFontFamily, Boolean, Boolean] of String = (
    (('Helv', 'HelvI'), ('HelvB', 'HelvBI')),
    (('Cour', 'CourI'), ('CourB', 'CourBI')),
    (('Times', 'TimesI'), ('TimesB', 'TimesBI')));
var
  lXRef: TPDFXRef;
  lFontDict, lFontsDict: TPDFDictionary;
begin
  Result := ResNames[AFamily, ABold, AItalic];
  if FAcroFormFontXRef[AFamily, ABold, AItalic] <> 0 then
    Exit;
  // non-embedded standard font: no descriptor or widths needed
  lXRef := CreateGlobalXRef;
  FAcroFormFontXRef[AFamily, ABold, AItalic] := GlobalXRefCount - 1;
  lFontDict := lXRef.Dict;
  lFontDict.AddName('Type', 'Font');
  lFontDict.AddName('Subtype', 'Type1');
  lFontDict.AddName('BaseFont', BaseNames[AFamily, ABold, AItalic]);
  lFontDict.AddName('Encoding', 'WinAnsiEncoding');
  lFontsDict := (GlobalXRefs[FAcroFormXRef].Dict.ValueByName('DR') as TPDFDictionary)
    .ValueByName('Font') as TPDFDictionary;
  lFontsDict.AddReference(Result, FAcroFormFontXRef[AFamily, ABold, AItalic]);
end;

function TPDFDocument.EnsureAcroFormZaDb: String;
var
  lXRef: TPDFXRef;
  lFontDict, lFontsDict: TPDFDictionary;
begin
  Result := 'ZaDb';
  if FAcroFormZaDbXRef <> 0 then
    Exit;
  lXRef := CreateGlobalXRef;
  FAcroFormZaDbXRef := GlobalXRefCount - 1;
  lFontDict := lXRef.Dict;
  lFontDict.AddName('Type', 'Font');
  lFontDict.AddName('Subtype', 'Type1');
  lFontDict.AddName('BaseFont', 'ZapfDingbats');
  lFontsDict := (GlobalXRefs[FAcroFormXRef].Dict.ValueByName('DR') as TPDFDictionary)
    .ValueByName('Font') as TPDFDictionary;
  lFontsDict.AddReference(Result, FAcroFormZaDbXRef);
end;

procedure TPDFDocument.AddAcroFieldStyle(const ADict: TPDFDictionary; const AField: TPDFAcroField;
  const AKind: TPDFAnnotKind);
var
  lBorder: TPDFAcroBorder;
  lBC, lBG: TARGBColor;
  lHasBorder: Boolean;
  lMK, lBS: TPDFDictionary;
  lArr: TPDFArray;

  function RGBStr(const AColor: TARGBColor): string;
  begin
    Result := TPDFObject.FloatStr(ARGBGetRed(AColor) / 255) + ' ' + TPDFObject.FloatStr(ARGBGetGreen(AColor) / 255)
      + ' ' + TPDFObject.FloatStr(ARGBGetBlue(AColor) / 255);
  end;

begin
  lBorder := AField.FStyle.FBorder;
  // not set: no border and no background, black on white for radio buttons
  if lBorder.FColorSet then
    lBC := lBorder.FColor
  else if AKind = akWidgetRadio then
    lBC := clBlack
  else
    lBC := clPDFNone;
  if AField.FStyle.FBackColorSet then
    lBG := AField.FStyle.FBackColor
  else if AKind = akWidgetRadio then
    lBG := clWhite
  else
    lBG := clPDFNone;
  lHasBorder := (lBC <> clPDFNone) and (lBorder.FSize > 0);
  if (not lHasBorder) and (lBG = clPDFNone) and (AKind <> akWidgetRadio) then
    Exit;

  lMK := CreateDictionary;
  ADict.AddElement('MK', lMK);
  if lHasBorder then
  begin
    lArr := CreateArray;
    lMK.AddElement('BC', lArr);
    lArr.AddFreeFormArrayValues(RGBStr(lBC));
  end;
  if lBG <> clPDFNone then
  begin
    lArr := CreateArray;
    lMK.AddElement('BG', lArr);
    lArr.AddFreeFormArrayValues(RGBStr(lBG));
  end;
  if AKind = akWidgetRadio then
    lMK.AddString('CA', 'l');   // circle

  if lHasBorder then
  begin
    lBS := CreateDictionary;
    ADict.AddElement('BS', lBS);
    lBS.AddElement('W', CreateFloat(lBorder.FSize));
    case lBorder.FStyle of
      absSolid:     lBS.AddName('S', 'S');
      absDashed:    lBS.AddName('S', 'D');
      absBeveled:   lBS.AddName('S', 'B');
      absInset:     lBS.AddName('S', 'I');
      absUnderline: lBS.AddName('S', 'U');
    end;
    if lBorder.FStyle = absDashed then
    begin
      lArr := CreateArray;
      lBS.AddElement('D', lArr);
      lArr.AddFreeFormArrayValues('3');
    end;
  end;
end;

procedure TPDFDocument.AddAcroStateNames(const ADict: TPDFDictionary; const AOnState: String);
var
  lAP, lN: TPDFDictionary;
begin
  lAP := CreateDictionary;
  ADict.AddElement('AP', lAP);
  lN := CreateDictionary;
  lAP.AddElement('N', lN);
  lN.AddElement(AOnState, TPDFNull.Create(Self));
  lN.AddElement('Off', TPDFNull.Create(Self));
end;

function TPDFDocument.CreateFormFieldEntry(const APageNum, AnnotNum: integer): integer;

var
  lDict, lAcroFormDict: TPDFDictionary;
  lFontRes, lColorCmd, lZaDb, lIdxStr: String;
  an: TPDFAnnot;
  lField: TPDFAcroField;
  ar, lOptsArr, lFieldsArr, lValArr, lIdxArr: TPDFArray;
  lXRef: TPDFXRef;
  s: string;
  i, flags: integer;
begin
  an := Pages[APageNum].Annots[AnnotNum];
  if an.FKind = akWidgetRadio then
  begin
    Result := CreateRadioFieldEntry(APageNum, AnnotNum);
    Exit;
  end;
  lField := an.Field;
  EnsureAcroForm;
  // before the field's own xref: its number is taken right after
  if an.FKind in [akWidgetText, akWidgetCombo, akWidgetListBox] then
  begin
    lFontRes := EnsureAcroFormFont(lField.FDAFamily, lField.FDABold, lField.FDAItalic);
    if lField.FDAColor = clBlack then
      lColorCmd := '0 g'
    else
      lColorCmd := TPDFColor.Command(False, lField.FDAColor);
  end;
  if (an.FKind = akWidgetCheckBox) and (lField.Style.Color <> clPDFNone) then
    lZaDb := EnsureAcroFormZaDb;

  lXRef := CreateGlobalXRef;
  lDict := lXRef.Dict;
  Result := GlobalXRefCount - 1;
  lField.FObjNum := Result;

  lDict.AddName('Type', 'Annot');
  lDict.AddName('Subtype', 'Widget');
  { Print flag }
  lDict.AddInteger('F', 4);

  ar := CreateArray;
  lDict.AddElement('Rect', ar);
  s := ar.FloatStr(an.FLeft);
  s := s + ' ' + ar.FloatStr(an.FBottom);
  s := s + ' ' + ar.FloatStr(an.FLeft + an.FWidth);
  s := s + ' ' + ar.FloatStr(an.FBottom + an.FHeight);
  ar.AddFreeFormArrayValues(s);

  lDict.AddString('T', lField.Name);

  // flags: ReadOnly=1, Required=2
  flags := 0;
  if lField.ReadOnly then flags := flags or 1;
  if lField.Required then flags := flags or 2;

  case an.FKind of
    akWidgetText:
      begin
        lDict.AddName('FT', 'Tx');
        lDict.AddString('V', lField.Value);
        lDict.AddString('DA', '/' + lFontRes + ' ' + lField.FDASize.ToString + ' Tf ' + lColorCmd);
        if lField.MaxLen > 0 then
          lDict.AddInteger('MaxLen', lField.MaxLen);
        if lField.Alignment <> atoLeft then
          lDict.AddInteger('Q', Ord(lField.Alignment));
        // Multiline flag
        if lField.Multiline then flags := flags or (1 shl 12);
      end;
    akWidgetCheckBox:
      begin
        lDict.AddName('FT', 'Btn');
        if lField.Checked then
        begin
          lDict.AddName('V', 'Yes');
          lDict.AddName('AS', 'Yes');
        end
        else
        begin
          lDict.AddName('V', 'Off');
          lDict.AddName('AS', 'Off');
        end;
        { /AP with the state names only, no streams: the viewer draws the check mark, its color comes from /DA. }
        AddAcroStateNames(lDict, 'Yes');
        if lField.Style.Color <> clPDFNone then
          lDict.AddString('DA', '/' + lZaDb + ' 0 Tf ' + TPDFColor.Command(False, lField.Style.Color));
      end;
    akWidgetCombo, akWidgetListBox:
      begin
        lDict.AddName('FT', 'Ch');
        // Combo flag, Edit flag
        if an.FKind = akWidgetCombo then
        begin
          flags := flags or (1 shl 17);
          if lField.Editable then
            flags := flags or (1 shl 18);
        end;
        // MultiSelect flag
        if (an.FKind = akWidgetListBox) and lField.MultiSelect then
          flags := flags or (1 shl 21);
        if an.FKind = akWidgetListBox then
        begin
          // /V: the selected item or an array of them, /I: their indexes
          if Length(lField.FListIndexes) = 1 then
            lDict.AddString('V', lField.Options[lField.FListIndexes[0]])
          else if Length(lField.FListIndexes) > 1 then
          begin
            lValArr := CreateArray;
            lDict.AddElement('V', lValArr);
            for i := 0 to High(lField.FListIndexes) do
              lValArr.AddItem(CreateString(lField.Options[lField.FListIndexes[i]]));
          end;
          if Length(lField.FListIndexes) > 0 then
          begin
            lIdxStr := '';
            for i := 0 to High(lField.FListIndexes) do
            begin
              if i > 0 then
                lIdxStr := lIdxStr + ' ';
              lIdxStr := lIdxStr + IntToStr(lField.FListIndexes[i]);
            end;
            lIdxArr := CreateArray;
            lDict.AddElement('I', lIdxArr);
            lIdxArr.AddFreeFormArrayValues(lIdxStr);
          end;
        end
        else
          lDict.AddString('V', lField.Value);
        lDict.AddString('DA', '/' + lFontRes + ' ' + lField.FDASize.ToString + ' Tf ' + lColorCmd);
        if lField.Alignment <> atoLeft then
          lDict.AddInteger('Q', Ord(lField.Alignment));
        if Assigned(lField.Options) and (lField.Options.Count > 0) then
        begin
          lOptsArr := CreateArray;
          lDict.AddElement('Opt', lOptsArr);
          for i := 0 to lField.Options.Count - 1 do
            lOptsArr.AddItem(CreateString(lField.Options[i]));
        end;
      end;
  end;

  lDict.AddInteger('Ff', flags);
  AddAcroFieldStyle(lDict, lField, an.FKind);

  // add to /AcroForm /Fields
  lAcroFormDict := GlobalXRefs[FAcroFormXRef].Dict;
  lFieldsArr := lAcroFormDict.ValueByName('Fields') as TPDFArray;
  lFieldsArr.AddItem(CreateReference(Result));
end;

function TPDFDocument.CreateRadioFieldEntry(const APageNum, AnnotNum: integer): integer;
var
  an: TPDFAnnot;
  lField: TPDFAcroField;
  lParent, lKid: TPDFDictionary;
  lKids, lOpt, lRect: TPDFArray;
  lParentNum, i, flags: integer;
  s, lZaDb: string;
begin
  an := Pages[APageNum].Annots[AnnotNum];
  lField := an.Field;
  EnsureAcroForm;
  if lField.Style.Color <> clPDFNone then
    lZaDb := EnsureAcroFormZaDb;

  // parent field: the on state of each button is its index in /Opt
  lParent := CreateGlobalXRef.Dict;
  lParentNum := GlobalXRefCount - 1;
  lField.FObjNum := lParentNum;
  flags := (1 shl 14) or (1 shl 15);   // NoToggleToOff, Radio
  if lField.ReadOnly then flags := flags or 1;
  if lField.Required then flags := flags or 2;
  lParent.AddName('FT', 'Btn');
  lParent.AddString('T', lField.Name);
  lParent.AddInteger('Ff', flags);
  if lField.FRadioIndex >= 0 then
    lParent.AddName('V', IntToStr(lField.FRadioIndex))
  else
    lParent.AddName('V', 'Off');
  lOpt := CreateArray;
  lParent.AddElement('Opt', lOpt);
  for i := 0 to lField.Options.Count - 1 do
    lOpt.AddItem(CreateString(lField.Options[i]));
  lKids := CreateArray;
  lParent.AddElement('Kids', lKids);
  // the color of the dot comes from /DA, inherited by the widgets
  if lField.Style.Color <> clPDFNone then
    lParent.AddString('DA', '/' + lZaDb + ' 0 Tf ' + TPDFColor.Command(False, lField.Style.Color));

  // one widget per option, with consecutive object numbers
  for i := 0 to lField.Options.Count - 1 do
  begin
    lKid := CreateGlobalXRef.Dict;
    if i = 0 then
      Result := GlobalXRefCount - 1;
    lKids.AddItem(CreateReference(GlobalXRefCount - 1));
    lKid.AddName('Type', 'Annot');
    lKid.AddName('Subtype', 'Widget');
    lKid.AddInteger('F', 4);
    lKid.AddReference('Parent', lParentNum);
    lRect := CreateArray;
    lKid.AddElement('Rect', lRect);
    s := lRect.FloatStr(an.FLeft + i * an.FRadioDX);
    s := s + ' ' + lRect.FloatStr(an.FBottom + i * an.FRadioDY);
    s := s + ' ' + lRect.FloatStr(an.FLeft + i * an.FRadioDX + an.FWidth);
    s := s + ' ' + lRect.FloatStr(an.FBottom + i * an.FRadioDY + an.FHeight);
    lRect.AddFreeFormArrayValues(s);
    if i = lField.FRadioIndex then
      lKid.AddName('AS', IntToStr(i))
    else
      lKid.AddName('AS', 'Off');
    // /AP with the state names only, no streams: the viewer draws the circle and the dot from /MK and /BS
    AddAcroFieldStyle(lKid, lField, akWidgetRadio);
    AddAcroStateNames(lKid, IntToStr(i));
  end;

  // add to /AcroForm /Fields
  (GlobalXRefs[FAcroFormXRef].Dict.ValueByName('Fields') as TPDFArray).AddItem(CreateReference(lParentNum));
end;

function TPDFDocument.CreateCIDToGIDMap(const AFontNum: integer): integer;
var
  lXRef: TPDFXRef;
begin
  lXRef := CreateGlobalXRef;
  result := GlobalXRefCount-1;

  lXRef.FStream := CreateStream(True);
  lXRef.FStream.AddItem(TCIDToGIDMap.Create(self, AFontNum));
end;

function TPDFDocument.CreateContentsEntry(const APageNum: integer): integer;
var
  Contents: TPDFXRef;
  lPageXRefNum: integer;
begin
  Contents:=CreateGlobalXRef;
  Contents.FStream:=CreateStream(False);
  Result:=GlobalXRefCount-1;
  { Use PageXRefOf: an annotation can allocate several xref objects (e.g. form fields). }
  lPageXRefNum := PageXRefOf(APageNum);
  GlobalXrefs[lPageXRefNum].Dict.AddReference('Contents',Result);
end;

procedure TPDFDocument.CreatePageStream(APage : TPDFPage; PageNum: integer);

var
  i: integer;
  PageStream : TPDFStream;

begin
  PageStream:=GlobalXRefs[PageNum].FStream;
  for i:=0 to APage.ObjectCount-1 do
    begin
    PageStream.AddItem(APage.Objects[i]);
    end;
end;

function TPDFDocument.CreateGlobalXRef: TPDFXRef;
begin
  Result:=Self.CreateXRef;
  AddGlobalXRef(Result);
end;

function TPDFDocument.AddGlobalXRef(AXRef: TPDFXRef): Integer;
begin
  Result:=FGlobalXRefs.Add(AXRef);
end;

function TPDFDocument.GlobalXRefByName(const AName: String): TPDFXRef;
begin
  Result:=FindGlobalXRef(AName);
  if Result=Nil then
    Raise EPDF.CreateFmt(rsErrNoGlobalDict,[AName]);
end;

function TPDFDocument.ImageStreamOptions: TPDFImageStreamOptions;
begin
  Result:=[];
  if (poCompressImages in Options) then
    Include(Result,isoCompressed);
  if (poUseImageTransparency in Options) then
    Include(Result,isoTransparent);
end;

function TPDFDocument.CreateLineStyles: TPDFLineStyleDefs;
begin
  Result:=TPDFLineStyleDefs.Create(TPDFLineStyleDef);
end;

function TPDFDocument.CreateSectionList: TPDFSectionList;
begin
  Result:=TPDFSectionList.Create(TPDFSection)
end;

function TPDFDocument.CreateFontDefs: TPDFFontDefs;
begin
  Result := TPDFFontDefs.Create(TPDFFont);
end;

function TPDFDocument.CreatePDFInfos: TPDFInfos;
begin
  Result:=TPDFInfos.Create;
end;

function TPDFDocument.CreatePDFImages: TPDFImages;
begin
  Result:=TPDFImages.Create(Self,TPDFImageItem);
end;

function TPDFDocument.CreatePDFPages: TPDFPages;
begin
  Result:=TPDFPages.Create(Self);
end;

constructor TPDFDocument.Create(AOwner : TComponent);
begin
  inherited Create(AOwner);
  FFontFiles:=TStringList.Create;
  FLineStyleDefs:=CreateLineStyles;
  FSections:=CreateSectionList;
  FFonts:=CreateFontDefs;
  FInfos:=CreatePDFInfos;
  FImages:=CreatePDFImages;
  FPages:=CreatePDFPages;
  FGraphicsStates:=TPDFGraphicsStates.Create(TPDFGraphicsStateItem);
  FShadings:=TPDFShadings.Create(TPDFShadingItem);
  FPatterns:=TPDFPatterns.Create(TPDFPatternItem);
  FForms:=TFPObjectList.Create(True);
  FOutlines:=TPDFOutlineItems.Create(TPDFOutlineItem);
  FPreferences:=True;
  FPageLayout:=lSingle;
  FDefaultPaperType:=ptA4;
  FDefaultOrientation:=ppoPortrait;
  FZoomValue:='100';
  FOptions := [poCompressFonts, poCompressImages];
  FUnitOfMeasure:=uomMillimeters;
  FLineCapStyle := plcsRoundCap;
end;

procedure TPDFDocument.StartDocument;

begin
  Reset;
  FAcroFormXRef := 0;
  FillChar(FAcroFormFontXRef, SizeOf(FAcroFormFontXRef), 0);
  FAcroFormZaDbXRef := 0;
  CreateRefTable;
  CreateTrailer;
  FCatalogue:=CreateCatalogEntry;
  CreateInfoEntry(poUTF16Info in Options);
  if poMetadataEntry in Options then
    CreateMetadataEntry;
  if not (poNoTrailerID in Options) then
    CreateTrailerID;
  CreatePreferencesEntry;
  if (FontDirectory = '') then
    FontDirectory:=ExtractFilePath(ParamStr(0));
end;

procedure TPDFDocument.Reset;
begin
  FLineStyleDefs.Clear;
  FFonts.Clear;
  FImages.Clear;
  FFontFiles.Clear;
  FGraphicsStates.Clear;
  FShadings.Clear;
  FPatterns.Clear;
  FForms.Clear;
  FOutlines.Clear;
  FreeAndNil(FPages);
  FPages:=CreatePDFPages;
  FreeAndNil(FSections);
  FSections:=CreateSectionList;
end;

destructor TPDFDocument.Destroy;

begin
  FreeAndNil(FLineStyleDefs);
  FreeAndNil(FInfos);
  FreeAndNil(FFonts);
  FreeAndNil(FImages);
  FreeAndNil(FFontFiles);
  FreeAndNil(FPages);
  FreeAndNil(FSections);
  FreeAndNil(FOutlines);
  FreeAndNil(FGraphicsStates);
  FreeAndNil(FShadings);
  FreeAndNil(FPatterns);
  FreeAndNil(FForms);
  Trailer.Free;
  FGlobalXRefs.Free;
  inherited;
end;

function TPDFDocument.CreateSectionPageOutLine(const S: TPDFSection;
  const PageOutLine, PageIndex, NewPage, ParentOutline, NextOutline,
  PrevOutLine: Integer): Integer; // Return pages ID

Var
  ADict: TPDFDictionary;
  Arr : TPDFArray;

begin
  ADict:=GlobalXRefs[ParentOutline].Dict;
  (ADict.ValueByName('Count') as TPDFInteger).Inc;
  // add page reference to outline destination
  ADict:=GlobalXRefs[PageOutLine].Dict;
  Arr:=(ADict.ValueByName('Dest') as TPDFArray);
  Arr.AddItem(CreateReference(NewPage));
  Arr.AddItem(CreateName('Fit'));
  Result:=PrevOutline;
  if PageIndex=0 then
    begin
    GlobalXRefs[ParentOutline].Dict.AddReference('First',GLobalXRefCount-1);
    Result:=GLobalXRefCount-1;
    // add page reference to parent outline destination
    ADict:=GlobalXRefs[ParentOutline].Dict;
    Arr:=(ADict.ValueByName('Dest') as TPDFArray);
    Arr.AddItem(CreateReference(NewPage));
    Arr.AddItem(CreateName('Fit'));
    end
  else
    begin
    GlobalXRefs[NextOutline].Dict.AddReference('Next',GLobalXRefCount-1);
    GlobalXRefs[PageOutLine].Dict.AddReference('Prev',PrevOutline);
    if (PageIndex<S.PageCount) then
      Result:=GLobalXRefCount-1;
    end;
  if PageIndex=S.PageCount-1 then
    GlobalXRefs[ParentOutline].Dict.AddReference('Last',GLobalXRefCount-1);
end;

function TPDFDocument.CreateSectionOutLine(const SectionIndex, OutLineRoot,
  ParentOutLine, NextSect, PrevSect: Integer): Integer; // Previous section

Var
  ADict: TPDFDictionary;

begin
  Result:=PrevSect;
  ADict:=GlobalXRefs[OutlineRoot].Dict;
  (ADict.ValueByName('Count') as TPDFInteger).Inc;
  if (SectionIndex=0) then
    begin
    GlobalXRefs[OutlineRoot].Dict.AddReference('First',GLobalXRefCount-1);
    Result:=GLobalXRefCount-1;
    end
  else
    begin
    GlobalXRefs[NextSect].Dict.AddReference('Next',GLobalXRefCount-1);
    GlobalXRefs[ParentOutline].Dict.AddReference('Prev', PrevSect);
    if (SectionIndex<Sections.Count-1) then
      Result:=GLobalXRefCount-1;
    end;
  if SectionIndex=Sections.Count-1 then
    GlobalXRefs[OutlineRoot].Dict.AddReference('Last',GLobalXRefCount-1);
end;

function TPDFDocument.CreateSectionsOutLine: Integer; // Parent page ID

var
  pc,j: integer;
  ParentOutline,TreeRoot,OutlineRoot : Integer;
  K,PageNum: integer;
  PageOutline, NextOutline, NextSect, NewPage, PrevOutline, PrevSect: integer;
  ADict: TPDFDictionary;
  Arr : TPDFArray;
  S : TPDFSection;
  GlobalPageIdx: integer;
  lSectionOutline: Boolean;

begin
  Result:=0;
  TreeRoot:=0;
  OutlineRoot:=0; // explicit init: must never be used uninitialized below
  lSectionOutline:=(poOutline in Options) and (Outlines.Count=0);

  // The outline (bookmark) root object must be created whenever bookmarks
  // are requested, regardless of how many sections the document has.
  // A single-section report with poOutline enabled is a perfectly valid
  // use case (e.g. one bookmark per generated page).
  If lSectionOutline or (Outlines.Count>0) then
    begin
    OutlineRoot:=CreateOutlines;
    // add outline reference to catalog dictionary
    GlobalXRefs[Catalogue].Dict.AddReference('Outlines',GLobalXRefCount-1);
    // add useoutline element to catalog dictionary
    GlobalXRefs[Catalogue].Dict.AddName('PageMode','UseOutlines');
    end;

  if (Sections.Count>1) then
    TreeRoot:=CreatePagesEntry(Result)
  else
    begin
    Result:=CreatePagesEntry(Result);
    TreeRoot:=Result;
    end;

  NextSect:=0;
  PrevSect:=0;
  PrevOutLine:=0;
  NextOutLine:=0;
  GlobalPageIdx:=0;
  for J:=0 to Sections.Count-1 do
    begin
    S:=Sections[J];
    if lSectionOutline then
      begin
      ParentOutline:=CreateOutlineEntry(OutlineRoot,j+1,-1,S.Title);
      PrevSect:=CreateSectionOutline(J,OutlineRoot,ParentOutLine,NextSect,PrevSect);
      NextSect:=ParentOutline;
      end;
    // a Pages node per section under the root
    if (Sections.Count>1) or (poOutline in options) then
      Result:=CreatePagesEntry(TreeRoot);
    for k:=0 to S.PageCount-1 do
      begin
      with S do
        NewPage:=CreatePageEntry(Result,GlobalPageIdx);
      RecordPageXRef(GlobalPageIdx, NewPage);
      // add zoom factor to catalog dictionary
      if (j=0) and (k=0) then
        begin
        ADict:=GlobalXRefByName('Catalog').Dict;
        Arr:=ADict.ValueByName('OpenAction') as TPDFArray;
        Arr.AddItem(CreateReference(NewPage));
        Arr.AddItem(CreateName('XYZ null null '+TPDFObject.FloatStr(StrToInt(FZoomValue) / 100), False));
        end;
      PageNum:=CreateContentsEntry(GlobalPageIdx); // pagenum = object number in the pdf file
      CreatePageStream(S.Pages[k],PageNum);
      if lSectionOutline then
        begin
        if S.PageTitles[k] <> '' then
          PageOutLine:=CreateOutlineEntry(ParentOutline,j+1,-1,S.PageTitles[k])
        else
          PageOutLine:=CreateOutlineEntry(ParentOutline,j+1,k+1,S.Title);
        CreateSectionPageOutLine(S,PageOutLine,K,NewPage,ParentOutLine,NextOutLine,PrevOutLine);
        NextOutline:=PageOutLine;
        end;
      Inc(GlobalPageIdx);
    end;
  end;
  // update count in root parent pages dictionary
  ADict:=GlobalXRefs[TreeRoot].Dict;
  Pc:=0;
  For J:=0 to Sections.Count-1 do
    Inc(Pc,Sections[J].PageCount);
  (ADict.ValueByName('Count') as TPDFInteger).Value:=PC;
  if Outlines.Count>0 then
    (GlobalXRefs[OutlineRoot].Dict.ValueByName('Count') as TPDFInteger).Value:=CreateOutlineItems(OutlineRoot,Outlines);
  // now that every page has a known xref object number, resolve all GoTo
  // destinations created by AddInternalLink (this allows links that point
  // forward to a page not yet written, e.g. an index page linking ahead)
  ResolvePendingGoToDestinations;
end;

procedure TPDFDocument.CreateFontEntries;
var
  i: integer;
  NumFont: integer;
  FontName: string;
begin
  // select the font type
  NumFont:=0;
  for i:=0 to Fonts.Count-1 do
  begin
    FontName := Fonts[i].Name;

    if IsStandardPDFFont(FontName) then
      CreateStdFont(FontName, NumFont)
    else if LoadFont(Fonts[i]) then
    begin
      if poSubsetFont in Options then
        Fonts[i].GenerateSubsetFont;
      CreateTtfFont(NumFont);
    end
    else
      CreateTp1Font(NumFont);  // not implemented yet

    Inc(NumFont);
  end;
end;

procedure TPDFDocument.CreateImageEntries;
Var
  I : Integer;
  IDict : TPDFDictionary;
begin
  for i:=0 to Images.Count-1 do
    begin
    CreateImageEntry(Images[i].Width,Images[i].Height,i,IDict);
    if Images[i].HasMask then
      CreateImageMaskEntry(Images[i].Width,Images[i].Height,i,IDict);
    end;
end;

procedure TPDFDocument.CreateAnnotEntries(const APageNum: integer; const APageDict: TPDFDictionary);
var
  i, k: integer;
  refnum: integer;
  ar: TPDFArray;
begin
  if GetTotalAnnotsCount = 0 then
    Exit;
  ar := CreateArray;
  APageDict.AddElement('Annots', ar);
  for i := 0 to Pages[APageNum].Annots.Count-1 do
  begin
    if Pages[APageNum].Annots[i].FKind = akEmpty then
      Continue;   // created with AddAnnot but never drawn
    refnum := CreateAnnotEntry(APageNum, i);
    ar.AddItem(CreateReference(refnum));
    // a radio group has one widget per option, with consecutive object numbers
    if Pages[APageNum].Annots[i].FKind = akWidgetRadio then
      for k := 1 to Pages[APageNum].Annots[i].Field.Options.Count - 1 do
        ar.AddItem(CreateReference(refnum + k));
  end;
end;

function TPDFDocument.GetForm(AIndex: Integer): TPDFForm;

begin
  if (AIndex < 0) or (AIndex >= FForms.Count) then
    raise EPDF.CreateFmt(rsErrInvalidFormIndex, [AIndex]);
  Result := TPDFForm(FForms[AIndex]);
end;


function TPDFDocument.GetFormCount: Integer;

begin
  Result := FForms.Count;
end;


function TPDFDocument.AddGraphicsState(AFillAlpha, AStrokeAlpha: TPDFFloat;
  ABlendMode: TPDFBlendMode; ASoftMask: TPDFSoftMaskKind;
  ASoftMaskForm: Integer): Integer;

var
  I: Integer;
  S: TPDFGraphicsStateItem;

begin
  for I := 0 to FGraphicsStates.Count - 1 do
    begin
    S := FGraphicsStates[I];
    if (S.FillAlpha = AFillAlpha) and (S.StrokeAlpha = AStrokeAlpha)
       and (S.BlendMode = ABlendMode) and (S.SoftMask = ASoftMask)
       and (S.SoftMaskForm = ASoftMaskForm) then
      Exit(I);
    end;
  S := FGraphicsStates.AddState;
  S.FillAlpha := AFillAlpha;
  S.StrokeAlpha := AStrokeAlpha;
  S.BlendMode := ABlendMode;
  S.SoftMask := ASoftMask;
  S.SoftMaskForm := ASoftMaskForm;
  Result := FGraphicsStates.Count - 1;
end;


function TPDFDocument.AddAxialShading(X0, Y0, X1, Y1: TPDFFloat;
  const AStops: array of TPDFShadingStop; AExtendStart: Boolean;
  AExtendEnd: Boolean; AGray: Boolean): Integer;

var
  S: TPDFShadingItem;
  I: Integer;

begin
  S := FShadings.AddShading;
  S.Kind := pshAxial;
  S.Coords[0] := X0;
  S.Coords[1] := Y0;
  S.Coords[2] := X1;
  S.Coords[3] := Y1;
  S.ExtendStart := AExtendStart;
  S.ExtendEnd := AExtendEnd;
  S.Gray := AGray;
  for I := 0 to High(AStops) do
    S.AddStop(AStops[I].Offset, AStops[I].Color);
  Result := FShadings.Count - 1;
end;


function TPDFDocument.AddRadialShading(X0, Y0, R0, X1, Y1, R1: TPDFFloat;
  const AStops: array of TPDFShadingStop; AExtendStart: Boolean;
  AExtendEnd: Boolean; AGray: Boolean): Integer;

var
  S: TPDFShadingItem;
  I: Integer;

begin
  S := FShadings.AddShading;
  S.Kind := pshRadial;
  S.Coords[0] := X0;
  S.Coords[1] := Y0;
  S.Coords[2] := R0;
  S.Coords[3] := X1;
  S.Coords[4] := Y1;
  S.Coords[5] := R1;
  S.ExtendStart := AExtendStart;
  S.ExtendEnd := AExtendEnd;
  S.Gray := AGray;
  for I := 0 to High(AStops) do
    S.AddStop(AStops[I].Offset, AStops[I].Color);
  Result := FShadings.Count - 1;
end;


function TPDFDocument.AddShadingPattern(AShading: Integer;
  const AMatrix: TPDFTransformMatrix): Integer;

var
  P: TPDFPatternItem;

begin
  P := FPatterns.AddPattern;
  P.Shading := AShading;
  P.Matrix := AMatrix;
  Result := FPatterns.Count - 1;
end;


function TPDFDocument.AddTilingPattern(AForm: Integer; AXStep,
  AYStep: TPDFFloat; const AMatrix: TPDFTransformMatrix): Integer;

var
  P: TPDFPatternItem;

begin
  P := FPatterns.AddPattern;
  P.Form := AForm;
  P.XStep := AXStep;
  P.YStep := AYStep;
  P.Matrix := AMatrix;
  Result := FPatterns.Count - 1;
end;


function TPDFDocument.AddForm(const ABBox: TPDFDimensions): TPDFForm;

begin
  Result := TPDFForm.Create(Self);
  Result.FBBox := ABBox;
  Result.FIndex := FForms.Count;
  FForms.Add(Result);
end;


procedure TPDFDocument.CreateShadingEntry(AItem: TPDFShadingItem);

  function ColorArray(AColor: TARGBColor): TPDFArray;
  begin
    Result := CreateArray;
    if AItem.Gray then
      Result.AddItem(CreateFloat(((AColor shr 16) and $FF) / 255))
    else
      begin
      Result.AddItem(CreateFloat(((AColor shr 16) and $FF) / 255));
      Result.AddItem(CreateFloat(((AColor shr 8) and $FF) / 255));
      Result.AddItem(CreateFloat((AColor and $FF) / 255));
      end;
  end;

  function StopFunction(const AFrom, ATo: TPDFShadingStop): TPDFDictionary;
  var
    D: TPDFArray;
  begin
    Result := CreateDictionary;
    Result.AddInteger('FunctionType', 2);
    D := CreateArray;
    D.AddItem(CreateInteger(0));
    D.AddItem(CreateInteger(1));
    Result.AddElement('Domain', D);
    Result.AddElement('C0', ColorArray(AFrom.Color));
    Result.AddElement('C1', ColorArray(ATo.Color));
    Result.AddInteger('N', 1);
  end;

var
  lDict, lFunc: TPDFDictionary;
  lArr, lFuncs, lBounds, lEncode: TPDFArray;
  lStops: TPDFShadingStopArray;
  I, N: Integer;
  lLast: TPDFFloat;

begin
  lDict := GlobalXRefs[AItem.FXRef].Dict;
  if AItem.Kind = pshAxial then
    lDict.AddInteger('ShadingType', 2)
  else
    lDict.AddInteger('ShadingType', 3);
  if AItem.Gray then
    lDict.AddName('ColorSpace', 'DeviceGray')
  else
    lDict.AddName('ColorSpace', 'DeviceRGB');
  lArr := CreateArray;
  lDict.AddElement('Coords', lArr);
  if AItem.Kind = pshAxial then
    N := 4
  else
    N := 6;
  for I := 0 to N - 1 do
    lArr.AddItem(CreateFloat(AItem.FCoords[I]));
  // The stops have to cover the whole of the domain, and rise strictly, so
  // the ends are repeated and equal offsets are pushed apart.
  lStops := Copy(AItem.Stops, 0, Length(AItem.Stops));
  if Length(lStops) = 0 then
    begin
    SetLength(lStops, 1);
    lStops[0].Offset := 0;
    lStops[0].Color := clBlack;
    end;
  if lStops[0].Offset > 0 then
    begin
    Insert(lStops[0], lStops, 0);
    lStops[0].Offset := 0;
    end;
  if lStops[High(lStops)].Offset < 1 then
    begin
    Insert(lStops[High(lStops)], lStops, Length(lStops));
    lStops[High(lStops)].Offset := 1;
    end;
  lLast := 0;
  for I := 0 to High(lStops) do
    begin
    if lStops[I].Offset < lLast then
      lStops[I].Offset := lLast;
    if (I > 0) and (I < High(lStops)) and (lStops[I].Offset <= lLast) then
      lStops[I].Offset := lLast + 0.001;
    lLast := lStops[I].Offset;
    end;
  if Length(lStops) = 1 then
    lFunc := StopFunction(lStops[0], lStops[0])
  else if Length(lStops) = 2 then
    lFunc := StopFunction(lStops[0], lStops[1])
  else
    begin
    lFunc := CreateDictionary;
    lFunc.AddInteger('FunctionType', 3);
    lArr := CreateArray;
    lArr.AddItem(CreateInteger(0));
    lArr.AddItem(CreateInteger(1));
    lFunc.AddElement('Domain', lArr);
    lFuncs := CreateArray;
    lBounds := CreateArray;
    lEncode := CreateArray;
    lFunc.AddElement('Functions', lFuncs);
    lFunc.AddElement('Bounds', lBounds);
    lFunc.AddElement('Encode', lEncode);
    for I := 0 to High(lStops) - 1 do
      begin
      lFuncs.AddItem(StopFunction(lStops[I], lStops[I + 1]));
      if I > 0 then
        lBounds.AddItem(CreateFloat(lStops[I].Offset));
      lEncode.AddItem(CreateInteger(0));
      lEncode.AddItem(CreateInteger(1));
      end;
    end;
  lDict.AddElement('Function', lFunc);
  lArr := CreateArray;
  lArr.AddItem(CreateBoolean(AItem.ExtendStart));
  lArr.AddItem(CreateBoolean(AItem.ExtendEnd));
  lDict.AddElement('Extend', lArr);
end;


procedure TPDFDocument.CreatePatternEntry(AItem: TPDFPatternItem);

var
  lDict, lRes: TPDFDictionary;
  lArr: TPDFArray;
  lForm: TPDFForm;
  lXRef: TPDFXRef;

begin
  lXRef := GlobalXRefs[AItem.FXRef];
  lDict := lXRef.Dict;
  lDict.AddName('Type', 'Pattern');
  if AItem.Shading >= 0 then
    begin
    lDict.AddInteger('PatternType', 2);
    lDict.AddReference('Shading', Shadings[AItem.Shading].FXRef);
    end
  else
    begin
    // A tiling pattern draws its form once per tile, so it needs a content
    // stream of its own and the form among its resources.
    lForm := Forms[AItem.Form];
    lDict.AddInteger('PatternType', 1);
    lDict.AddInteger('PaintType', 1);
    lDict.AddInteger('TilingType', 1);
    lArr := CreateArray;
    lArr.AddItem(CreateFloat(lForm.BBox.L));
    lArr.AddItem(CreateFloat(lForm.BBox.B));
    lArr.AddItem(CreateFloat(lForm.BBox.R));
    lArr.AddItem(CreateFloat(lForm.BBox.T));
    lDict.AddElement('BBox', lArr);
    lDict.AddElement('XStep', CreateFloat(AItem.XStep));
    lDict.AddElement('YStep', CreateFloat(AItem.YStep));
    lRes := CreateDictionary;
    lDict.AddElement('Resources', lRes);
    AddExtendedResourcesTo(lRes, -1);
    lXRef.FStream := CreateStream(True);
    lXRef.FStream.AddItem(TPDFFreeFormString.Create(Self,
      '/Fm' + IntToStr(AItem.Form) + ' Do' + CRLF));
    end;
  lArr := CreateArray;
  lArr.AddItem(CreateFloat(AItem.Matrix.A));
  lArr.AddItem(CreateFloat(AItem.Matrix.B));
  lArr.AddItem(CreateFloat(AItem.Matrix.C));
  lArr.AddItem(CreateFloat(AItem.Matrix.D));
  lArr.AddItem(CreateFloat(AItem.Matrix.E));
  lArr.AddItem(CreateFloat(AItem.Matrix.F));
  lDict.AddElement('Matrix', lArr);
end;


procedure TPDFDocument.CreateGraphicsStateEntry(AItem: TPDFGraphicsStateItem);

const
  BlendNames: array[TPDFBlendMode] of String = ('Normal', 'Multiply',
    'Screen', 'Overlay', 'Darken', 'Lighten', 'ColorDodge', 'ColorBurn',
    'HardLight', 'SoftLight', 'Difference', 'Exclusion');

var
  lDict, lMask: TPDFDictionary;

begin
  lDict := GlobalXRefs[AItem.FXRef].Dict;
  lDict.AddName('Type', 'ExtGState');
  if AItem.FillAlpha >= 0 then
    lDict.AddElement('ca', CreateFloat(AItem.FillAlpha));
  if AItem.StrokeAlpha >= 0 then
    lDict.AddElement('CA', CreateFloat(AItem.StrokeAlpha));
  if AItem.BlendMode <> pbmNormal then
    lDict.AddName('BM', BlendNames[AItem.BlendMode]);
  if (AItem.SoftMask <> psmNone) and (AItem.SoftMaskForm >= 0) then
    begin
    lMask := CreateDictionary;
    if AItem.SoftMask = psmAlpha then
      lMask.AddName('S', 'Alpha')
    else
      lMask.AddName('S', 'Luminosity');
    lMask.AddReference('G', Forms[AItem.SoftMaskForm].FXRef);
    lDict.AddElement('SMask', lMask);
    end;
  if lDict.ElementCount = 1 then
    // A state that changes nothing still has to be a dictionary a viewer
    // accepts.
    lDict.AddElement('ca', CreateFloat(1));
end;


procedure TPDFDocument.CreateFormEntry(AForm: TPDFForm);

var
  lXRef: TPDFXRef;
  lDict, lRes, lGroup: TPDFDictionary;
  lArr: TPDFArray;
  I: Integer;

begin
  lXRef := GlobalXRefs[AForm.FXRef];
  lDict := lXRef.Dict;
  lDict.AddName('Type', 'XObject');
  lDict.AddName('Subtype', 'Form');
  lDict.AddInteger('FormType', 1);
  lArr := CreateArray;
  lArr.AddItem(CreateFloat(AForm.BBox.L));
  lArr.AddItem(CreateFloat(AForm.BBox.B));
  lArr.AddItem(CreateFloat(AForm.BBox.R));
  lArr.AddItem(CreateFloat(AForm.BBox.T));
  lDict.AddElement('BBox', lArr);
  lArr := CreateArray;
  lArr.AddItem(CreateFloat(AForm.FormMatrix.A));
  lArr.AddItem(CreateFloat(AForm.FormMatrix.B));
  lArr.AddItem(CreateFloat(AForm.FormMatrix.C));
  lArr.AddItem(CreateFloat(AForm.FormMatrix.D));
  lArr.AddItem(CreateFloat(AForm.FormMatrix.E));
  lArr.AddItem(CreateFloat(AForm.FormMatrix.F));
  lDict.AddElement('Matrix', lArr);
  if AForm.Group then
    begin
    lGroup := CreateDictionary;
    lGroup.AddName('S', 'Transparency');
    lGroup.AddName('CS', 'DeviceRGB');
    lGroup.AddElement('I', CreateBoolean(AForm.Isolated));
    lGroup.AddElement('K', CreateBoolean(AForm.Knockout));
    lDict.AddElement('Group', lGroup);
    end;
  lRes := CreateDictionary;
  lDict.AddElement('Resources', lRes);
  AddExtendedResourcesTo(lRes, AForm.Index);
  lXRef.FStream := CreateStream(False);
  for I := 0 to AForm.ObjectCount - 1 do
    lXRef.FStream.AddItem(AForm.Objects[I]);
end;


procedure TPDFDocument.AddExtendedResourcesTo(AResources: TPDFDictionary;
  AExcludeForm: Integer);

var
  I: Integer;
  lSub, lPage: TPDFDictionary;
  lItem: TPDFDictionaryItem;

begin
  if FGraphicsStates.Count > 0 then
    begin
    lSub := CreateDictionary;
    AResources.AddElement('ExtGState', lSub);
    for I := 0 to FGraphicsStates.Count - 1 do
      lSub.AddReference('GS' + IntToStr(I), FGraphicsStates[I].FXRef);
    end;
  if FShadings.Count > 0 then
    begin
    lSub := CreateDictionary;
    AResources.AddElement('Shading', lSub);
    for I := 0 to FShadings.Count - 1 do
      lSub.AddReference('Sh' + IntToStr(I), FShadings[I].FXRef);
    end;
  if FPatterns.Count > 0 then
    begin
    lSub := CreateDictionary;
    AResources.AddElement('Pattern', lSub);
    for I := 0 to FPatterns.Count - 1 do
      lSub.AddReference('P' + IntToStr(I), FPatterns[I].FXRef);
    end;
  if (FForms.Count = 0) and (Images.Count = 0) then
    Exit;
  if (Images.Count = 0) and (FForms.Count = 1) and (AExcludeForm = 0) then
    Exit;
  lSub := TPDFDictionary(AResources.FindValue('XObject'));
  if lSub = nil then
    begin
    lSub := CreateDictionary;
    AResources.AddElement('XObject', lSub);
    end;
  // A form is drawn inside a page as well as inside another form, so it
  // needs the images of the document beside the other forms.
  if AExcludeForm >= 0 then
    begin
    lPage := PageResources;
    if lPage <> nil then
      begin
      lPage := TPDFDictionary(lPage.FindValue('XObject'));
      if lPage <> nil then
        for I := 0 to lPage.ElementCount - 1 do
          begin
          lItem := lPage.Elements[I];
          if (lItem.Value is TPDFReference) and (lItem.FKey.Name <> '')
             and (lItem.FKey.Name[1] = 'I') then
            lSub.AddReference(lItem.FKey.Name,
              TPDFReference(lItem.Value).Value);
          end;
      end;
    end;
  for I := 0 to FForms.Count - 1 do
    if I <> AExcludeForm then
      lSub.AddReference('Fm' + IntToStr(I), Forms[I].FXRef);
end;


procedure TPDFDocument.CreateExtendedResources;

var
  I: Integer;
  lXRef: TPDFXRef;
  lDict: TPDFDictionary;

begin
  if (FGraphicsStates.Count = 0) and (FShadings.Count = 0)
     and (FPatterns.Count = 0) and (FForms.Count = 0) then
    Exit;
  // Every object is numbered before any of them is written: they refer to
  // one another in both directions.
  for I := 0 to FShadings.Count - 1 do
    begin
    FShadings[I].FXRef := GlobalXRefCount;
    CreateGlobalXRef;
    end;
  for I := 0 to FPatterns.Count - 1 do
    begin
    FPatterns[I].FXRef := GlobalXRefCount;
    CreateGlobalXRef;
    end;
  for I := 0 to FForms.Count - 1 do
    begin
    Forms[I].FXRef := GlobalXRefCount;
    CreateGlobalXRef;
    end;
  for I := 0 to FGraphicsStates.Count - 1 do
    begin
    FGraphicsStates[I].FXRef := GlobalXRefCount;
    CreateGlobalXRef;
    end;
  for I := 0 to FShadings.Count - 1 do
    CreateShadingEntry(FShadings[I]);
  for I := 0 to FPatterns.Count - 1 do
    CreatePatternEntry(FPatterns[I]);
  for I := 0 to FForms.Count - 1 do
    CreateFormEntry(Forms[I]);
  for I := 0 to FGraphicsStates.Count - 1 do
    CreateGraphicsStateEntry(FGraphicsStates[I]);
  // The pages may use everything.
  for I := 1 to GlobalXRefCount - 1 do
    begin
    lXRef := GlobalXRefs[I];
    lDict := lXRef.Dict;
    if (lDict.ElementCount = 0) or not (lDict.Values[0] is TPDFName) then
      Continue;
    if TPDFName(lDict.Values[0]).Name <> 'Page' then
      Continue;
    lDict := TPDFDictionary(lDict.FindValue('Resources'));
    if lDict <> nil then
      AddExtendedResourcesTo(lDict, -1);
    end;
end;


function TPDFDocument.PageResources: TPDFDictionary;

var
  I: Integer;
  lDict: TPDFDictionary;

begin
  Result := nil;
  for I := 1 to GlobalXRefCount - 1 do
    begin
    lDict := GlobalXRefs[I].Dict;
    if (lDict.ElementCount = 0) or not (lDict.Values[0] is TPDFName) then
      Continue;
    if TPDFName(lDict.Values[0]).Name <> 'Page' then
      Continue;
    Result := TPDFDictionary(lDict.FindValue('Resources'));
    if Result <> nil then
      Exit;
    end;
end;


procedure TPDFDocument.SaveToStream(const AStream: TStream);
var
  i, XRefPos: integer;
begin
  CreateSectionsOutLine;
  CreateFontEntries;
  CreateImageEntries;
  CreateExtendedResources;
  (Trailer.ValueByName('Size') as TPDFInteger).Value:=GlobalXRefCount;
  AStream.Position:=0;
  TPDFObject.WriteString(PDF_VERSION+CRLF, AStream);
  TPDFObject.WriteString(PDF_BINARY_BLOB+CRLF, AStream); // write some binary data as recommended in PDF Spec section 3.4.1 (File Header)
  // write numbered indirect objects
  for i:=1 to GlobalXRefCount-1 do
    begin
    XRefPos:=AStream.Position;
    WriteObject(i, AStream);
    GlobalXRefs[i].Offset:=XRefPos;
    end;
  XRefPos:=AStream.Position;
  // write xref table
  TPDFObject.WriteString('xref'+CRLF+'0 '+IntToStr(GlobalXRefCount)+CRLF, AStream);
  with GlobalXRefs[0] do
    TPDFObject.WriteString(FormatPDFInt(Offset, 10)+' '+FormatPDFInt(PDF_MAX_GEN_NUM, 5)+' f'+CRLF, AStream);
  WriteXRefTable(AStream);
  // write trailer
  TPDFObject.WriteString('trailer'+CRLF, AStream);
  Trailer.Write(AStream);
  // write offset of last xref table
  TPDFObject.WriteString(CRLF+'startxref'+CRLF+IntToStr(XRefPos)+CRLF, AStream);
  TPDFObject.WriteString(PDF_FILE_END, AStream);
end;

procedure TPDFDocument.SaveToFile(const AFileName: String);

Var
  F : TFileStream;

begin
  F:=TFileStream.Create(AFileName,fmCreate);
  try
    SaveToStream(F);
  finally
    F.Free;
  end;
end;

function TPDFDocument.IsStandardPDFFont(AFontName: string): boolean;
begin
  { Acrobat Reader expects us to be case sensitive. Other PDF viewers are case-insensitive. }
  if (AFontName='Courier') or (AFontName='Courier-Bold') or (AFontName='Courier-Oblique') or (AFontName='Courier-BoldOblique')
      or (AFontName='Helvetica') or (AFontName='Helvetica-Bold') or (AFontName='Helvetica-Oblique') or (AFontName='Helvetica-BoldOblique')
      or (AFontName='Times-Roman') or (AFontName='Times-Bold') or (AFontName='Times-Italic') or (AFontName='Times-BoldItalic')
      or (AFontName='Symbol')
      or (AFontName='ZapfDingbats') then
    Result := True
  else
    Result := False;
end;

function TPDFDocument.CreateEmbeddedFont(const APage: TPDFPage; AFontIndex: Integer;
  AFontSize: TPDFFloat; const ASimulateBold: Boolean;
  const ASimulateItalic: Boolean): TPDFEmbeddedFont;
begin
  Result:=TPDFEmbeddedFont.Create(Self, APage, AFontIndex, AFontSize, ASimulateBold, ASimulateItalic);
end;

function TPDFDocument.CreateText(X, Y: TPDFFloat; AText: AnsiString; const AFont: TPDFEmbeddedFont;
  const ADegrees: single; const AUnderline: boolean; const AStrikethrough: boolean): TPDFText;
begin
  Result:=TPDFText.Create(Self, X, Y, AText, AFont, ADegrees, AUnderline, AStrikeThrough);
end;

function TPDFDocument.CreateText(X, Y: TPDFFloat; AText: UTF8String; const AFont: TPDFEmbeddedFont;
  const ADegrees: single; const AUnderline: boolean; const AStrikethrough: boolean): TPDFUTF8Text;
begin
  Result := TPDFUTF8Text.Create(Self, X, Y, AText, AFont, ADegrees, AUnderline, AStrikeThrough);
end;

function TPDFDocument.CreateText(X, Y: TPDFFloat; AText: UnicodeString; const AFont: TPDFEmbeddedFont;
  const ADegrees: single; const AUnderline: boolean; const AStrikethrough: boolean): TPDFUTF16Text;
begin
  Result := TPDFUTF16Text.Create(Self, X, Y, AText, AFont, ADegrees, AUnderline, AStrikeThrough);
end;

function TPDFDocument.CreateRectangle(const X,Y,W,H, ALineWidth: TPDFFloat; const AFill, AStroke: Boolean): TPDFRectangle;
begin
  Result:=TPDFRectangle.Create(Self,X,Y,W,H,ALineWidth,AFill, AStroke);
end;

function TPDFDocument.CreateRoundedRectangle(const X, Y, W, H, ARadius, ALineWidth: TPDFFloat;
    const AFill, AStroke: Boolean): TPDFRoundedRectangle;
begin
  Result := TPDFRoundedRectangle.Create(Self, X, Y, W, H, ARadius, ALineWidth, AFill, AStroke);
end;

function TPDFDocument.CreateColor(AColor: TARGBColor; AStroke: Boolean): TPDFColor;
begin
  Result:=TPDFColor.Create(Self,AStroke,AColor);
end;

function TPDFDocument.CreateBoolean(AValue: Boolean): TPDFBoolean;
begin
  Result:=TPDFBoolean.Create(Self,AValue);
end;

function TPDFDocument.CreateInteger(AValue: Integer): TPDFInteger;
begin
  Result:=TPDFInteger.Create(Self,AValue);
end;

function TPDFDocument.CreateFloat(AValue: TPDFFloat): TPDFFloatObject;
begin
  Result:= TPDFFloatObject.Create(Self, AValue);
end;

function TPDFDocument.CreateReference(AValue: Integer): TPDFReference;
begin
  Result:=TPDFReference.Create(Self,AValue);
end;

function TPDFDocument.CreateString(const AValue: String): TPDFString;
begin
  Result:=TPDFString.Create(Self,AValue);
end;

function TPDFDocument.CreateUTF16String(const AValue: UnicodeString; const AFontIndex: integer): TPDFUTF16String;
begin
  Result:=TPDFUTF16String.Create(Self,AValue,aFontIndex);
end;

function TPDFDocument.CreateUTF8String(const AValue: UTF8String; const AFontIndex: integer): TPDFUTF8String;
begin
  Result := TPDFUTF8String.Create(self, AValue, AFontIndex);
end;

function TPDFDocument.CreateLineStyle(APenStyle: TPDFPenStyle; const ALineWidth: TPDFFloat): TPDFLineStyle;
begin
  Result := TPDFLineStyle.Create(Self, APenStyle, 0, ALineWidth);
end;

function TPDFDocument.CreateLineStyle(ADashArray: TDashArray; const
  ALineWidth: TPDFFloat): TPDFLineStyle;
begin
  Result := TPDFLineStyle.Create(Self, ADashArray, 0, ALineWidth);
end;

function TPDFDocument.CreateLineCapStyle(ALineCapStyle: TPDFLineCapStyle): TPDFCapStyle;
begin
  Result := TPDFCapStyle.Create(Self, ALineCapStyle);
end;

function TPDFDocument.CreateLineJoinStyle(ALineJoinStyle: TPDFLineJoinStyle): TPDFJoinStyle;
begin
  Result := TPDFJoinStyle.Create(Self, ALineJoinStyle);
end;

function TPDFDocument.CreateMiterLimit(AMiterLimit: TPDFFloat): TPDFMiterLimit;
begin
  Result := TPDFMiterLimit.Create(Self, AMiterLimit);
end;

function TPDFDocument.CreateName(AValue: String; const AMustEscape: boolean = True): TPDFName;
begin
  Result:=TPDFName.Create(Self,AValue,AMustEscape);
end;

function TPDFDocument.CreateStream(OwnsObjects : Boolean = True): TPDFStream;
begin
  Result:=TPDFStream.Create(Self,OwnsObjects);
end;

function TPDFDocument.CreateDictionary: TPDFDictionary;
begin
  Result:=TPDFDictionary.Create(Self);
end;

function TPDFDocument.CreateXRef: TPDFXRef;
begin
  Result:=TPDFXRef.Create(Self);
end;

function TPDFDocument.CreateArray: TPDFArray;
begin
  Result:=TPDFArray.Create(Self);
end;

function TPDFDocument.CreateImage(const ALeft, ABottom, AWidth,
  AHeight: TPDFFloat; ANumber: integer): TPDFImage;
begin
  Result:=TPDFImage.Create(Self,ALeft,ABottom,AWidth,AHeight,ANumber);
end;

function TPDFDocument.AddFont(AName: String): Integer;
var
  F: TPDFFont;
begin
  // reuse existing font definition if it exists
  Result:=Fonts.FindFont(AName);
  if Result>=0 then exit;
  F := Fonts.AddFontDef;
  F.Name := AName;
  F.IsStdFont := True;
  Result := Fonts.Count-1;
end;

function TPDFDocument.AddFont(AFontFile: String; AName: String): Integer;
var
  F: TPDFFont;
  lFName: string;
begin
  // reuse existing font definition if it exists
  Result:=Fonts.FindFont(AName);
  if Result>=0 then exit;
  F := Fonts.AddFontDef;
  if ExtractFilePath(AFontFile) <> '' then
    // assume AFontFile is the full path to the TTF file
    lFName := AFontFile
  else
    // assume it's just the TTF filename
    lFName := IncludeTrailingPathDelimiter(FontDirectory)+AFontFile;
  F.FontFile := lFName;
  F.Name := AName;
  F.IsStdFont := False;
  Result := Fonts.Count-1;
end;

function TPDFDocument.AddFont(AFontStream: TStream; AName: String): Integer;
var
  F: TPDFFont;
begin
  // reuse existing font definition if it exists
  Result:=Fonts.FindFont(AName);
  if Result>=0 then exit;
  F := Fonts.AddFontDef;
  F.Name := AName;
  F.IsStdFont := False;
  F.LoadFromStream(AFontStream);
  Result := Fonts.Count-1;
end;

function TPDFDocument.AddLineStyleDef(ALineWidth: TPDFFloat; AColor: TARGBColor;
  APenStyle: TPDFPenStyle): Integer;

Var
  F : TPDFLineStyleDef;

begin
  F:=FLineStyleDefs.AddLineStyleDef;
  F.LineWidth:=ALineWidth;
  F.Color:=AColor;
  F.PenStyle:=APenStyle;
  F.DashArray:=[];
  Result:=FLineStyleDefs.Count-1;
end;

function TPDFDocument.AddLineStyleDef(ALineWidth: TPDFFloat; AColor: TARGBColor;
  ADashArray: TDashArray) : Integer;
begin
  Result := AddLineStyleDef(ALineWidth, AColor, ppsSolid);
  if Result >= 0 then
    LineStyles[Result].DashArray := ADashArray;
end;

initialization
  PDFFormatSettings:= DefaultFormatSettings;
  PDFFormatSettings.DecimalSeparator := '.';
  PDFFormatSettings.ThousandSeparator := ',';
  PDFFormatSettings.DateSeparator := '/';
  PDFFormatSettings.TimeSeparator := ':';
end.

