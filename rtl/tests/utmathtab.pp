{ Tests for the hyperbolic functions, Hypot, Ldexp and Frexp of the math unit,
  compared with correctly rounded reference values. }
unit utmathtab;

{$mode objfpc}{$H+}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Math, System.PUnit, utrtl, utsettings;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, Math, punit, utrtl, utsettings;
{$ENDIF FPC_DOTTEDUNITS}

type
  TRefCase = record
    x: QWord;
    ref: QWord;
  end;
  THypotCase = record
    x: QWord;
    y: QWord;
    ref: QWord;
  end;
  TDoubleCase = record
    x: QWord;
    p: Integer;
    ref: QWord;
  end;
  TSingleCase = record
    x: LongWord;
    p: Integer;
    ref: LongWord;
  end;
  TDoubleFunc = function(aX: Double): Double;

{ Bit patterns of the arguments and of the correctly rounded result }
const
  SecHCases: array[1..14] of TRefCase = (
    (x: QWord($0000000000000000); ref: QWord($3FF0000000000000)), { 0.0 -> 1.0 }
    (x: QWord($3DDB7CDFD9D7BDBB); ref: QWord($3FF0000000000000)), { 1e-10 -> 1.0 }
    (x: QWord($BDDB7CDFD9D7BDBB); ref: QWord($3FF0000000000000)), { -1e-10 -> 1.0 }
    (x: QWord($3FE0000000000000); ref: QWord($3FEC60D1FF040DD0)), { 0.5 -> 0.8868188839700739 }
    (x: QWord($3FF0000000000000); ref: QWord($3FE4BCDC50ED6BE7)), { 1.0 -> 0.6480542736638853 }
    (x: QWord($BFF0000000000000); ref: QWord($3FE4BCDC50ED6BE7)), { -1.0 -> 0.6480542736638853 }
    (x: QWord($4000000000000000); ref: QWord($3FD102E75A02F642)), { 2.0 -> 0.26580222883407967 }
    (x: QWord($4034000000000000); ref: QWord($3E31B48655F37267)), { 20.0 -> 4.122307244877116e-09 }
    (x: QWord($C034000000000000); ref: QWord($3E31B48655F37267)), { -20.0 -> 4.122307244877116e-09 }
    (x: QWord($4085E00000000000); ref: QWord($00E14F2B0FB9307F)), { 700.0 -> 1.971935308751954e-304 }
    (x: QWord($4086280000000000); ref: QWord($00117FCABBC04671)), { 709.0 -> 2.4335615012468463e-308 }
    (x: QWord($C086280000000000); ref: QWord($00117FCABBC04671)), { -709.0 -> 2.4335615012468463e-308 }
    (x: QWord($408F400000000000); ref: QWord($0000000000000000)), { 1000.0 -> 0.0 }
    (x: QWord($C08F400000000000); ref: QWord($0000000000000000))  { -1000.0 -> 0.0 }
  );
  CscHCases: array[1..18] of TRefCase = (
    (x: QWord($01A56E1FC2F8F359); ref: QWord($7E37E43C8800759B)), { 1e-300 -> 9.999999999999999e+299 }
    (x: QWord($81A56E1FC2F8F359); ref: QWord($FE37E43C8800759B)), { -1e-300 -> -9.999999999999999e+299 }
    (x: QWord($3DDB7CDFD9D7BDBB); ref: QWord($4202A05F20000000)), { 1e-10 -> 10000000000.0 }
    (x: QWord($BDDB7CDFD9D7BDBB); ref: QWord($C202A05F20000000)), { -1e-10 -> -10000000000.0 }
    (x: QWord($3E45798EE2308C3A); ref: QWord($4197D78400000000)), { 1e-08 -> 100000000.0 }
    (x: QWord($3EE4F8B588E368F1); ref: QWord($40F869FFFFFE409B)), { 1e-05 -> 99999.99999833333 }
    (x: QWord($3FB999999999999A); ref: QWord($4023F77A033A0953)), { 0.1 -> 9.983352757296108 }
    (x: QWord($3FE0000000000000); ref: QWord($3FFEB45DC88DEFED)), { 0.5 -> 1.9190347513349437 }
    (x: QWord($3FE0000000000001); ref: QWord($3FFEB45DC88DEFEB)), { 0.5000000000000001 -> 1.9190347513349433 }
    (x: QWord($BFE0000000000001); ref: QWord($BFFEB45DC88DEFEB)), { -0.5000000000000001 -> -1.9190347513349433 }
    (x: QWord($3FF0000000000000); ref: QWord($3FEB3AB8A78B90C1)), { 1.0 -> 0.8509181282393216 }
    (x: QWord($BFF0000000000000); ref: QWord($BFEB3AB8A78B90C1)), { -1.0 -> -0.8509181282393216 }
    (x: QWord($4000000000000000); ref: QWord($3FD1A567DE21E2A6)), { 2.0 -> 0.2757205647717832 }
    (x: QWord($4034000000000000); ref: QWord($3E31B48655F37267)), { 20.0 -> 4.122307244877116e-09 }
    (x: QWord($4085E00000000000); ref: QWord($00E14F2B0FB9307F)), { 700.0 -> 1.971935308751954e-304 }
    (x: QWord($4086280000000000); ref: QWord($00117FCABBC04671)), { 709.0 -> 2.4335615012468463e-308 }
    (x: QWord($C086280000000000); ref: QWord($80117FCABBC04671)), { -709.0 -> -2.4335615012468463e-308 }
    (x: QWord($408F400000000000); ref: QWord($0000000000000000))  { 1000.0 -> 0.0 }
  );
  ArcCscHCases: array[1..19] of TRefCase = (
    (x: QWord($3E112E0BE826D695); ref: QWord($40356A9A0B23D188)), { 1e-09 -> 21.416413017506358 }
    (x: QWord($BE112E0BE826D695); ref: QWord($C0356A9A0B23D188)), { -1e-09 -> -21.416413017506358 }
    (x: QWord($16687E92154EF7AC); ref: QWord($407CD35CD6CAD20F)), { 1e-200 -> 461.2101657793691 }
    (x: QWord($96687E92154EF7AC); ref: QWord($C07CD35CD6CAD20F)), { -1e-200 -> -461.2101657793691 }
    (x: QWord($3FF0000000000000); ref: QWord($3FEC34366179D427)), { 1.0 -> 0.881373587019543 }
    (x: QWord($BFF0000000000000); ref: QWord($BFEC34366179D427)), { -1.0 -> -0.881373587019543 }
    (x: QWord($7E37E43C8800759C); ref: QWord($01A56E1FC2F8F359)), { 1e+300 -> 1e-300 }
    (x: QWord($FE37E43C8800759C); ref: QWord($81A56E1FC2F8F359)), { -1e+300 -> -1e-300 }
    (x: QWord($3FE0000000000000); ref: QWord($3FF719218313D087)), { 0.5 -> 1.4436354751788103 }
    (x: QWord($BFE0000000000000); ref: QWord($BFF719218313D087)), { -0.5 -> -1.4436354751788103 }
    (x: QWord($4000000000000000); ref: QWord($3FDECC2CAEC5160A)), { 2.0 -> 0.48121182505960347 }
    (x: QWord($C000000000000000); ref: QWord($BFDECC2CAEC5160A)), { -2.0 -> -0.48121182505960347 }
    (x: QWord($39B4484BFEEBC2A0); ref: QWord($4051715325F7F438)), { 1e-30 -> 69.77069997038132 }
    (x: QWord($B9B4484BFEEBC2A0); ref: QWord($C051715325F7F438)), { -1e-30 -> -69.77069997038132 }
    (x: QWord($0000000000000001); ref: QWord($40874910D52D3052)), { 5e-324 -> 745.1332191019412 }
    (x: QWord($8000000000000001); ref: QWord($C0874910D52D3052)), { -5e-324 -> -745.1332191019412 }
    (x: QWord($4202A05F20000000); ref: QWord($3DDB7CDFD9D7BDBB)), { 1e10 -> 1e-10 }
    (x: QWord($C202A05F20000000); ref: QWord($BDDB7CDFD9D7BDBB)), { -1e10 -> -1e-10 }
    (x: QWord($3FE8000000000000); ref: QWord($3FF193EA7AAD030B))  { 0.75 -> 1.0986122886681098 }
  );
  ArcSecHCases: array[1..9] of TRefCase = (
    (x: QWord($3E112E0BE826D695); ref: QWord($40356A9A0B23D188)), { 1e-09 -> 21.416413017506358 }
    (x: QWord($01A56E1FC2F8F359); ref: QWord($40859BBFD8B83E44)), { 1e-300 -> 691.4686750787737 }
    (x: QWord($0000000000000001); ref: QWord($40874910D52D3052)), { 5e-324 -> 745.1332191019412 }
    (x: QWord($3FE0000000000000); ref: QWord($3FF5124271980435)), { 0.5 -> 1.3169578969248168 }
    (x: QWord($3FD0000000000000); ref: QWord($400081EB4B421591)), { 0.25 -> 2.0634370688955603 }
    (x: QWord($3FECCCCCCCCCCCCD); ref: QWord($3FDDE5B56F322278)), { 0.9 -> 0.46714530810326194 }
    (x: QWord($3FEFFFFFFF800000); ref: QWord($3F06A09E66A4F22A)), { 1-2^-30 -> 4.315837289190314e-05 }
    (x: QWord($3FEFFFFFFFFFFFFE); ref: QWord($3E56A09E667F3BCD)), { 1-2^-52 -> 2.1073424255447017e-08 }
    (x: QWord($3FF0000000000000); ref: QWord($0000000000000000))  { 1.0 -> 0.0 }
  );
  ArcCotHCases: array[1..10] of TRefCase = (
    (x: QWord($3FF8000000000000); ref: QWord($3FE9C041F7ED8D33)), { 1.5 -> 0.8047189562170501 }
    (x: QWord($BFF8000000000000); ref: QWord($BFE9C041F7ED8D33)), { -1.5 -> -0.8047189562170501 }
    (x: QWord($4202A05F20000000); ref: QWord($3DDB7CDFD9D7BDBB)), { 1e10 -> 1e-10 }
    (x: QWord($C202A05F20000000); ref: QWord($BDDB7CDFD9D7BDBB)), { -1e10 -> -1e-10 }
    (x: QWord($4415AF1D78B58C40); ref: QWord($3BC79CA10C924223)), { 1e+20 -> 1e-20 }
    (x: QWord($C415AF1D78B58C40); ref: QWord($BBC79CA10C924223)), { -1e+20 -> -1e-20 }
    (x: QWord($7E37E43C8800759C); ref: QWord($01A56E1FC2F8F359)), { 1e+300 -> 1e-300 }
    (x: QWord($3FF0000000400000); ref: QWord($40257CD0E7046820)), { 1+2^-30 -> 10.743781298911983 }
    (x: QWord($BFF0000000400000); ref: QWord($C0257CD0E7046820)), { -(1+2^-30) -> -10.743781298911983 }
    (x: QWord($4008000000000000); ref: QWord($3FD62E42FEFA39EF))  { 3.0 -> 0.34657359027997264 }
  );
  ArSinHCases: array[1..21] of TRefCase = (
    (x: QWord($601DD55745CBB7ED); ref: QWord($407659805ACD1225)), { 1e+155 -> 357.593836594637 }
    (x: QWord($E01DD55745CBB7ED); ref: QWord($C07659805ACD1225)), { -1e+155 -> -357.593836594637 }
    (x: QWord($7E37E43C8800759C); ref: QWord($40859BBFD8B83E44)), { 1e+300 -> 691.4686750787737 }
    (x: QWord($FE37E43C8800759C); ref: QWord($C0859BBFD8B83E44)), { -1e+300 -> -691.4686750787737 }
    (x: QWord($7FEFFFFFFFFFFFFF); ref: QWord($408633CE8FB9F87E)), { MaxDouble -> 710.475860073944 }
    (x: QWord($3DDB7CDFD9D7BDBB); ref: QWord($3DDB7CDFD9D7BDBB)), { 1e-10 -> 1e-10 }
    (x: QWord($BDDB7CDFD9D7BDBB); ref: QWord($BDDB7CDFD9D7BDBB)), { -1e-10 -> -1e-10 }
    (x: QWord($01A56E1FC2F8F359); ref: QWord($01A56E1FC2F8F359)), { 1e-300 -> 1e-300 }
    (x: QWord($0000000000000001); ref: QWord($0000000000000001)), { 5e-324 -> 5e-324 }
    (x: QWord($3FD0000000000000); ref: QWord($3FCFACFB2399E637)), { 0.25 -> 0.24746646154726346 }
    (x: QWord($BFD0000000000000); ref: QWord($BFCFACFB2399E637)), { -0.25 -> -0.24746646154726346 }
    (x: QWord($3FE0000000000000); ref: QWord($3FDECC2CAEC5160A)), { 0.5 -> 0.48121182505960347 }
    (x: QWord($3FE8000000000000); ref: QWord($3FE62E42FEFA39EF)), { 0.75 -> 0.6931471805599453 }
    (x: QWord($3FF0000000000000); ref: QWord($3FEC34366179D427)), { 1.0 -> 0.881373587019543 }
    (x: QWord($4000000000000000); ref: QWord($3FF719218313D087)), { 2.0 -> 1.4436354751788103 }
    (x: QWord($4024000000000000); ref: QWord($4007FC5C506D2BDB)), { 10.0 -> 2.99822295029797 }
    (x: QWord($416312D000000000); ref: QWord($4030CFAD9C367C43)), { 1e7 -> 16.811242831518268 }
    (x: QWord($4190000000000000); ref: QWord($4032B708872320E2)), { 2^26 -> 18.714973875118524 }
    (x: QWord($4190000004000000); ref: QWord($4032B708876320E2)), { 2^26+1 -> 18.714973890019685 }
    (x: QWord($4197D78400000000); ref: QWord($40331D23D3AD26E5)), { 1e8 -> 19.11382792451231 }
    (x: QWord($4415AF1D78B58C40); ref: QWord($40475F57369E9343))  { 1e+20 -> 46.74484904044086 }
  );
  ArCosHCases: array[1..11] of TRefCase = (
    (x: QWord($3FF0000000000000); ref: QWord($0000000000000000)), { 1.0 -> 0.0 }
    (x: QWord($3FF0000000000001); ref: QWord($3E56A09E667F3BCC)), { 1+2^-52 -> 2.1073424255447014e-08 }
    (x: QWord($3FF8000000000000); ref: QWord($3FEECC2CAEC5160A)), { 1.5 -> 0.9624236501192069 }
    (x: QWord($4000000000000000); ref: QWord($3FF5124271980435)), { 2.0 -> 1.3169578969248168 }
    (x: QWord($4024000000000000); ref: QWord($4007F21ED1CE05D4)), { 10.0 -> 2.993222846126381 }
    (x: QWord($416312D000000000); ref: QWord($4030CFAD9C367C42)), { 1e7 -> 16.811242831518264 }
    (x: QWord($4190000000000000); ref: QWord($4032B708872320E2)), { 2^26 -> 18.714973875118524 }
    (x: QWord($4197D78400000000); ref: QWord($40331D23D3AD26E5)), { 1e8 -> 19.11382792451231 }
    (x: QWord($601DD55745CBB7ED); ref: QWord($407659805ACD1225)), { 1e+155 -> 357.593836594637 }
    (x: QWord($7E37E43C8800759C); ref: QWord($40859BBFD8B83E44)), { 1e+300 -> 691.4686750787737 }
    (x: QWord($7FEFFFFFFFFFFFFF); ref: QWord($408633CE8FB9F87E))  { MaxDouble -> 710.475860073944 }
  );
  ArTanHCases: array[1..14] of TRefCase = (
    (x: QWord($01A56E1FC2F8F359); ref: QWord($01A56E1FC2F8F359)), { 1e-300 -> 1e-300 }
    (x: QWord($81A56E1FC2F8F359); ref: QWord($81A56E1FC2F8F359)), { -1e-300 -> -1e-300 }
    (x: QWord($3DDB7CDFD9D7BDBB); ref: QWord($3DDB7CDFD9D7BDBB)), { 1e-10 -> 1e-10 }
    (x: QWord($BDDB7CDFD9D7BDBB); ref: QWord($BDDB7CDFD9D7BDBB)), { -1e-10 -> -1e-10 }
    (x: QWord($3FD0000000000000); ref: QWord($3FD058AEFA811452)), { 0.25 -> 0.25541281188299536 }
    (x: QWord($BFD0000000000000); ref: QWord($BFD058AEFA811452)), { -0.25 -> -0.25541281188299536 }
    (x: QWord($3FE0000000000000); ref: QWord($3FE193EA7AAD030B)), { 0.5 -> 0.5493061443340549 }
    (x: QWord($3FE8000000000000); ref: QWord($3FEF2272AE325A57)), { 0.75 -> 0.9729550745276566 }
    (x: QWord($BFE8000000000000); ref: QWord($BFEF2272AE325A57)), { -0.75 -> -0.9729550745276566 }
    (x: QWord($3FECCCCCCCCCCCCD); ref: QWord($3FF78E360604B32D)), { 0.9 -> 1.4722194895832204 }
    (x: QWord($3FEFFFFFFF800000); ref: QWord($40257CD0E7006820)), { 1-2^-30 -> 10.743781298446322 }
    (x: QWord($BFEFFFFFFF800000); ref: QWord($C0257CD0E7006820)), { -(1-2^-30) -> -10.743781298446322 }
    (x: QWord($3FEFFFFFFFFFFFFF); ref: QWord($4032B708872320E2)), { 1-2^-53 -> 18.714973875118524 }
    (x: QWord($BFEFFFFFFFFFFFFF); ref: QWord($C032B708872320E2))  { -(1-2^-53) -> -18.714973875118524 }
  );
  LnXP1Cases: array[1..11] of TRefCase = (
    (x: QWord($01A56E1FC2F8F359); ref: QWord($01A56E1FC2F8F359)), { 1e-300 -> 1e-300 }
    (x: QWord($3DDB7CDFD9D7BDBB); ref: QWord($3DDB7CDFD9D1D693)), { 1e-10 -> 9.999999999500001e-11 }
    (x: QWord($BDDB7CDFD9D7BDBB); ref: QWord($BDDB7CDFD9DDA4E3)), { -1e-10 -> -1.00000000005e-10 }
    (x: QWord($3FE0000000000000); ref: QWord($3FD9F323ECBF984C)), { 0.5 -> 0.4054651081081644 }
    (x: QWord($BFE0000000000000); ref: QWord($BFE62E42FEFA39EF)), { -0.5 -> -0.6931471805599453 }
    (x: QWord($BCA0000000000000); ref: QWord($BCA0000000000000)), { -2^-53 -> -1.1102230246251565e-16 }
    (x: QWord($4008000000000000); ref: QWord($3FF62E42FEFA39EF)), { 3.0 -> 1.3862943611198906 }
    (x: QWord($4010000000000000); ref: QWord($3FF9C041F7ED8D33)), { 4.0 -> 1.6094379124341003 }
    (x: QWord($4202A05F20000000); ref: QWord($4037069E2AA3184E)), { 1e10 -> 23.025850930040455 }
    (x: QWord($7E37E43C8800759C); ref: QWord($4085963447F87FB5)), { 1e+300 -> 690.7755278982137 }
    (x: QWord($BFEFFFFFFFFFFFFF); ref: QWord($C0425E4F7B2737FA))  { -(1-2^-53) -> -36.7368005696771 }
  );
  HypotCases: array[1..17] of THypotCase = (
    (x: QWord($4008000000000000); y: QWord($4010000000000000); ref: QWord($4014000000000000)), { 3.0, 4.0 -> 5.0 }
    (x: QWord($C008000000000000); y: QWord($4010000000000000); ref: QWord($4014000000000000)), { -3.0, 4.0 -> 5.0 }
    (x: QWord($4008000000000000); y: QWord($C010000000000000); ref: QWord($4014000000000000)), { 3.0, -4.0 -> 5.0 }
    (x: QWord($4014000000000000); y: QWord($0000000000000000); ref: QWord($4014000000000000)), { 5.0, 0.0 -> 5.0 }
    (x: QWord($0000000000000000); y: QWord($C014000000000000); ref: QWord($4014000000000000)), { 0.0, -5.0 -> 5.0 }
    (x: QWord($7E37E43C8800759C); y: QWord($7E37E43C8800759C); ref: QWord($7E40E4D50F99B211)), { 1e+300, 1e+300 -> 1.4142135623730952e+300 }
    (x: QWord($FE37E43C8800759C); y: QWord($01A56E1FC2F8F359); ref: QWord($7E37E43C8800759C)), { -1e+300, 1e-300 -> 1e+300 }
    (x: QWord($7FE1CCF385EBC8A0); y: QWord($7FE1CCF385EBC8A0); ref: QWord($7FE92C80954C51F5)), { 1e+308, 1e+308 -> 1.4142135623730951e+308 }
    (x: QWord($01A56E1FC2F8F359); y: QWord($01A56E1FC2F8F359); ref: QWord($01AE4E8D12762225)), { 1e-300, 1e-300 -> 1.414213562373095e-300 }
    (x: QWord($0000000000000001); y: QWord($0000000000000001); ref: QWord($0000000000000001)), { 5e-324, 5e-324 -> 5e-324 }
    (x: QWord($00000000000007E8); y: QWord($00000000000017B8); ref: QWord($0000000000001900)), { 1e-320, 3e-320 -> 3.162e-320 }
    (x: QWord($3FF0000000000000); y: QWord($3DDB7CDFD9D7BDBB); ref: QWord($3FF0000000000000)), { 1.0, 1e-10 -> 1.0 }
    (x: QWord($3DDB7CDFD9D7BDBB); y: QWord($3FF0000000000000); ref: QWord($3FF0000000000000)), { 1e-10, 1.0 -> 1.0 }
    (x: QWord($3FF0000000000000); y: QWord($3FF0000000000000); ref: QWord($3FF6A09E667F3BCD)), { 1.0, 1.0 -> 1.4142135623730951 }
    (x: QWord($3FB999999999999A); y: QWord($3FC999999999999A); ref: QWord($3FCC9F25C5BFEDDA)), { 0.1, 0.2 -> 0.223606797749979 }
    (x: QWord($5FE7DDDF6B095FF1); y: QWord($5FE7DDDF6B095FF1); ref: QWord($5FF0E0551A9EDEA1)), { 1e+154, 1e+154 -> 1.414213562373095e+154 }
    (x: QWord($7FEFFFFFFFFFFFFF); y: QWord($3FF0000000000000); ref: QWord($7FEFFFFFFFFFFFFF))  { 1.7976931348623157e+308, 1.0 -> 1.7976931348623157e+308 }
  );
  DoubleCases: array[1..18] of TDoubleCase = (
    (x: QWord($3FF0000000000000); p: -1030; ref: QWord($0000100000000000)), { 1.0, -1030 -> 8.691694759794e-311 }
    (x: QWord($0DF0000000000000); p: 1500; ref: QWord($6BB0000000000000)), { 2^-800, 1500 -> 2^700 }
    (x: QWord($6BB0000000000000); p: -1200; ref: QWord($20B0000000000000)), { 2^700, -1200 -> 2^-500 }
    (x: QWord($BFF0000000000000); p: -1030; ref: QWord($8000100000000000)), { -1.0, -1030 -> -8.691694759794e-311 }
    (x: QWord($3FF0000000000000); p: -1074; ref: QWord($0000000000000001)), { 1.0, -1074 -> 5e-324 }
    (x: QWord($3FF0000000000000); p: -1075; ref: QWord($0000000000000000)), { 1.0, -1075 -> 0.0 }
    (x: QWord($3FF8000000000000); p: -1075; ref: QWord($0000000000000001)), { 1.5, -1075 -> 5e-324 }
    (x: QWord($4008000000000000); p: -1075; ref: QWord($0000000000000002)), { 3.0, -1075 -> 1e-323 }
    (x: QWord($3FF0000000000000); p: -1076; ref: QWord($0000000000000000)), { 1.0, -1076 -> 0.0 }
    (x: QWord($3FEFFFFFFFFFFFFF); p: -1022; ref: QWord($0010000000000000)), { 1-2^-53, -1022 -> 2.2250738585072014e-308 }
    (x: QWord($3FEFFFFFFFFFFFFE); p: -1022; ref: QWord($000FFFFFFFFFFFFF)), { 1-2^-52, -1022 -> 2.225073858507201e-308 }
    (x: QWord($0000000000000001); p: 1074; ref: QWord($3FF0000000000000)), { 5e-324, 1074 -> 1.0 }
    (x: QWord($0000000000000001); p: -1; ref: QWord($0000000000000000)), { 5e-324, -1 -> 0.0 }
    (x: QWord($3FF0000000000000); p: 1023; ref: QWord($7FE0000000000000)), { 1.0, 1023 -> 8.98846567431158e+307 }
    (x: QWord($3FE8000000000000); p: 1025; ref: QWord($7FF0000000000000)), { 0.75, 1025 -> +Inf }
    (x: QWord($3FF0000000000000); p: 1024; ref: QWord($7FF0000000000000)), { 1.0, 1024 -> +Inf }
    (x: QWord($BFF0000000000000); p: 2000; ref: QWord($FFF0000000000000)), { -1.0, 2000 -> -Inf }
    (x: QWord($3FB999999999999A); p: -1040; ref: QWord($0000000066666666))  { 0.1, -1040 -> 8.48798316e-315 }
  );
  SingleCases: array[1..15] of TSingleCase = (
    (x: $3F800000; p: -140; ref: $00000200), { 1.0, -140 }
    (x: $0D800000; p: 150; ref: $58800000), { 2^-100, 150 -> 2^50 }
    (x: $71800000; p: -150; ref: $26800000), { 2^100, -150 -> 2^-50 }
    (x: $BF800000; p: -140; ref: $80000200), { -1.0, -140 }
    (x: $3F800000; p: -149; ref: $00000001), { 1.0, -149 }
    (x: $3F800000; p: -150; ref: $00000000), { 1.0, -150 }
    (x: $3FC00000; p: -150; ref: $00000001), { 1.5, -150 }
    (x: $40400000; p: -150; ref: $00000002), { 3.0, -150 }
    (x: $3F800000; p: -151; ref: $00000000), { 1.0, -151 }
    (x: $3F7FFFFF; p: -126; ref: $00800000), { 1-2^-24, -126 -> smallest normal }
    (x: $3F7FFFFE; p: -126; ref: $007FFFFF), { 1-2^-23, -126 }
    (x: $00000001; p: 149; ref: $3F800000), { 2^-149, 149 -> 1.0 }
    (x: $3F800000; p: 127; ref: $7F000000), { 1.0, 127 }
    (x: $3F800000; p: 128; ref: $7F800000), { 1.0, 128 -> +Inf }
    (x: $3DCCCCCD; p: -130; ref: $0000CCCD)  { 0.1, -130 }
  );


// Returns the double with bit pattern aBits
function BitsToDouble(aBits: QWord): Double;

begin
  Move(aBits,Result,SizeOf(Result));
end;


// Returns the bit pattern of aValue
function DoubleToBits(aValue: Double): QWord;

begin
  Move(aValue,Result,SizeOf(Result));
end;


// Double overloads of the functions

function DoubleArcCscH(aX: Double): Double;

begin
  Result:=ArcCscH(aX);
end;


function DoubleArcSecH(aX: Double): Double;

begin
  Result:=ArcSecH(aX);
end;


function DoubleArcCotH(aX: Double): Double;

begin
  Result:=ArcCotH(aX);
end;


function DoubleArSinH(aX: Double): Double;

begin
  Result:=ArSinH(aX);
end;


function DoubleArCosH(aX: Double): Double;

begin
  Result:=ArCosH(aX);
end;


function DoubleArTanH(aX: Double): Double;

begin
  Result:=ArTanH(aX);
end;


function DoubleArcTanH(aX: Double): Double;

begin
  Result:=ArcTanH(aX);
end;


function DoubleLnXP1(aX: Double): Double;

begin
  Result:=LnXP1(aX);
end;


function DoubleSecH(aX: Double): Double;

begin
  Result:=SecH(aX);
end;


function DoubleCscH(aX: Double): Double;

begin
  Result:=CscH(aX);
end;


// Returns aFunc(aX), or NaN with aError set to the class name of a raised exception
function Call(aFunc: TDoubleFunc; aX: Double; out aError: string): Double;

begin
  aError:='';
  try
    Result:=aFunc(aX);
  except
    on E: Exception do
      begin
      aError:=E.ClassName;
      Result:=NaN;
      end;
  end;
end;


// Returns true when aValue differs from aRef by at most aRel relative to aRef
function RelClose(aValue, aRef, aRel: Float): Boolean;

begin
  Result:=Abs(aValue-aRef)<=Abs(aRef)*aRel;
end;


// Fails unless aValue is within aMaxUlp units in the last place of the double with bit pattern aRef
procedure CheckUlp(const aText: string; aValue: Double; aRef: QWord; aMaxUlp: Integer);

var
  lGot, lDiff: QWord;

begin
  lGot:=DoubleToBits(aValue);
  if lGot>aRef then
    lDiff:=lGot-aRef
  else
    lDiff:=aRef-lGot;
  AssertTrue(aText+'='+FloatToStr(aValue)+', expected '+FloatToStr(BitsToDouble(aRef))+' ('+IntToStr(lDiff)+' ulp)',lDiff<=aMaxUlp);
end;


// Checks aFunc for every case of aCases
procedure CheckTable(const aName: string; aFunc: TDoubleFunc; const aCases: array of TRefCase);

var
  i: Integer;
  lX, lValue: Double;
  lText, lError: string;

begin
  for i:=0 to High(aCases) do
    begin
    lX:=BitsToDouble(aCases[i].x);
    lText:=aName+'('+FloatToStr(lX)+')';
    lValue:=Call(aFunc,lX,lError);
    AssertEquals(lText+' raises no exception','',lError);
    CheckUlp(lText,lValue,aCases[i].ref,4);
    end;
end;


// Checks that aFunc(aX) returns aExpected without raising an exception, comparing bit patterns
procedure CheckSpecial(const aName: string; aFunc: TDoubleFunc; aX, aExpected: Double);

var
  lValue: Double;
  lText, lError: string;

begin
  lText:=aName+'('+FloatToStr(aX)+')';
  lValue:=Call(aFunc,aX,lError);
  AssertEquals(lText+' raises no exception','',lError);
  AssertTrue(lText+'='+FloatToStr(lValue)+', expected '+FloatToStr(aExpected),DoubleToBits(lValue)=DoubleToBits(aExpected));
end;


// Checks that aFunc(NaN) returns NaN without raising an exception
procedure CheckNaN(const aName: string; aFunc: TDoubleFunc);

var
  lValue: Double;
  lError: string;

begin
  lValue:=Call(aFunc,NaN,lError);
  AssertEquals(aName+'(NaN) raises no exception','',lError);
  AssertTrue(aName+'(NaN) is NaN',IsNan(lValue));
end;


// Checks that aFunc(aX) raises the exception class aExpected
procedure CheckRaises(const aName: string; aFunc: TDoubleFunc; aX: Double; const aExpected: string);

var
  lError: string;

begin
  Call(aFunc,aX,lError);
  AssertEquals(aName+'('+FloatToStr(aX)+') exception',aExpected,lError);
end;


{ ---------------------------------------------------------------------
  Hyperbolic functions
  ---------------------------------------------------------------------}

procedure TestTanH;

begin
  AssertTrue('tw39867: TanH(-354)',TanH(-354)=-1);
  AssertTrue('tw39867: TanH(-355)',TanH(-355)=-1);
end;


procedure TestSecHCscH;

var
  lZero, lNegZero, lValue: Double;
  lSingle: Single;
{$ifdef FPC_HAS_TYPE_EXTENDED}
  lExt: Extended;
{$endif}

begin
  CheckTable('SecH',@DoubleSecH,SecHCases);
  CheckTable('CscH',@DoubleCscH,CscHCases);

  lZero:=0;
  lNegZero:=-lZero;
  CheckSpecial('SecH',@DoubleSecH,Infinity,lZero);
  CheckSpecial('SecH',@DoubleSecH,NegInfinity,lZero);
  CheckNaN('SecH',@DoubleSecH);
  CheckSpecial('CscH',@DoubleCscH,Infinity,lZero);
  CheckSpecial('CscH',@DoubleCscH,NegInfinity,lNegZero);
  CheckNaN('CscH',@DoubleCscH);
  CheckRaises('CscH',@DoubleCscH,lZero,'EZeroDivide');

  lSingle:=50;
  AssertTrue('Single SecH(50)',RelClose(SecH(lSingle),3.8574996959278355660e-22,1e-6));
  AssertTrue('Single CscH(50)',RelClose(CscH(lSingle),3.8574996959278355660e-22,1e-6));
  lSingle:=1e-10;
  AssertTrue('Single CscH(1e-10)',RelClose(CscH(lSingle),1e10,1e-6));
  lSingle:=1e-30;
  AssertTrue('Single CscH(1e-30)',RelClose(CscH(lSingle),1e30,1e-6));
  lSingle:=-1000;
  AssertTrue('Single SecH(-1000) is 0',SecH(lSingle)=0);
  AssertTrue('Single CscH(-1000) is -0',DoubleToBits(CscH(lSingle))=DoubleToBits(lNegZero));

{$ifdef FPC_HAS_TYPE_EXTENDED}
  lExt:=1e-10;
  AssertTrue('Extended CscH(1e-10)',RelClose(CscH(lExt),9.9999999999999999999833333e9,1e-17));
  lExt:=1e-3;
  AssertTrue('Extended CscH(1e-3)',RelClose(CscH(lExt),9.9999983333335277777572751e2,1e-17));
  lExt:=11300;
  AssertTrue('Extended SecH(11300)',RelClose(SecH(lExt),5.9345048474305935630653591e-4908,1e-15));
  lExt:=20000;
  AssertTrue('Extended SecH(20000) is 0',SecH(lExt)=0);
  AssertTrue('Extended CscH(20000) is 0',CscH(lExt)=0);
{$endif}

  SetExceptionMask(exAllArithmeticExceptions);
  lValue:=CscH(lZero);
  AssertTrue('masked CscH(0) is +Inf',DoubleToBits(lValue)=DoubleToBits(Infinity));
  lValue:=CscH(lNegZero);
  AssertTrue('masked CscH(-0) is -Inf',DoubleToBits(lValue)=DoubleToBits(NegInfinity));
  lValue:=SecH(1000.0);
  AssertTrue('masked SecH(1000) is 0',lValue=0);
end;


procedure TestArcCscH;

var
  lSingle: Single;
  lZero, lNegZero: Double;
{$ifdef FPC_HAS_TYPE_EXTENDED}
  lExt: Extended;
{$endif}

begin
  CheckTable('ArcCscH',@DoubleArcCscH,ArcCscHCases);
  lZero:=0;
  lNegZero:=-lZero;
  CheckSpecial('ArcCscH',@DoubleArcCscH,lZero,Infinity);
  CheckSpecial('ArcCscH',@DoubleArcCscH,lNegZero,NegInfinity);
  CheckSpecial('ArcCscH',@DoubleArcCscH,Infinity,lZero);
  CheckSpecial('ArcCscH',@DoubleArcCscH,NegInfinity,lNegZero);
  CheckNaN('ArcCscH',@DoubleArcCscH);
  lSingle:=-1e-9;
  AssertTrue('Single ArcCscH(-1e-9)',SameValue(ArcCscH(lSingle),Single(-21.416413),1e-5));
  lSingle:=1e-30;
  AssertTrue('Single ArcCscH(1e-30)',SameValue(ArcCscH(lSingle),Single(69.7707),1e-4));
  lSingle:=1e30;
  AssertTrue('Single ArcCscH(1e30)',SameValue(ArcCscH(lSingle),Single(1e-30),Single(1e-36)));
{$ifdef FPC_HAS_TYPE_EXTENDED}
  lExt:=-1e-9;
  AssertTrue('Extended ArcCscH(-1e-9)',SameValue(ArcCscH(lExt),Extended(-21.416413017506358),1e-13));
  lExt:=1e-4000;
  AssertTrue('Extended ArcCscH(1e-4000)',SameValue(ArcCscH(lExt),Extended(9211.0335191567427),1e-12));
  lExt:=1e300;
  AssertTrue('Extended ArcCscH(1e300)',SameValue(ArcCscH(lExt),Extended(1e-300),Extended(1e-313)));
{$endif}
end;


procedure TestArcCotH;

var
  lSingle: Single;

begin
  CheckTable('ArcCotH',@DoubleArcCotH,ArcCotHCases);
  CheckSpecial('ArcCotH',@DoubleArcCotH,1.0,Infinity);
  CheckSpecial('ArcCotH',@DoubleArcCotH,-1.0,NegInfinity);
  CheckSpecial('ArcCotH',@DoubleArcCotH,Infinity,0);
  CheckNaN('ArcCotH',@DoubleArcCotH);
  lSingle:=1e20;
  AssertTrue('Single ArcCotH(1e20)',SameValue(ArcCotH(lSingle),Single(1e-20),Single(1e-26)));
end;


// Checks that ArcSecH(aX) raises EInvalidOp or returns NaN
procedure CheckArcSecHDomain(aX: Double);

var
  lValue: Double;
  lText, lError: string;

begin
  lText:='ArcSecH('+FloatToStr(aX)+')';
  lValue:=Call(@DoubleArcSecH,aX,lError);
  if lError='' then
    AssertTrue(lText+'='+FloatToStr(lValue)+', expected NaN or EInvalidOp',IsNan(lValue))
  else
    AssertEquals(lText+' exception','EInvalidOp',lError);
end;


procedure TestArcSecH;

var
  lSingle: Single;
  lDouble: Double;
{$ifdef FPC_HAS_TYPE_EXTENDED}
  lExt: Extended;
{$endif}

begin
  CheckTable('ArcSecH',@DoubleArcSecH,ArcSecHCases);
  CheckSpecial('ArcSecH',@DoubleArcSecH,0,Infinity);
  CheckNaN('ArcSecH',@DoubleArcSecH);

  lSingle:=1;
  AssertTrue('Single ArcSecH(1) is 0',ArcSecH(lSingle)=0);
  lSingle:=0;
  AssertTrue('Single ArcSecH(0) is +Inf',ArcSecH(lSingle)=Infinity);
  lSingle:=1;
  lSingle:=lSingle-Ldexp(lSingle,-24);
  AssertTrue('Single ArcSecH(1-2^-24)',RelClose(ArcSecH(lSingle),3.4526699157604251908e-4,1e-6));
  lSingle:=1;
  lSingle:=lSingle-Ldexp(lSingle,-12);
  AssertTrue('Single ArcSecH(1-2^-12)',RelClose(ArcSecH(lSingle),2.2099335098031397862e-2,1e-6));
  lSingle:=0.5;
  AssertTrue('Single ArcSecH(0.5)',RelClose(ArcSecH(lSingle),1.3169578969248167086,1e-6));

  lDouble:=1;
  AssertTrue('Double ArcSecH(1) is 0',ArcSecH(lDouble)=0);
  lDouble:=0.9;
  AssertTrue('Double ArcSecH(0.9)',RelClose(ArcSecH(lDouble),4.6714530810326201813e-1,1e-15));
  CheckArcSecHDomain(-0.5);
  CheckArcSecHDomain(-1.0);
  CheckArcSecHDomain(1.5);
  CheckArcSecHDomain(Infinity);

{$ifdef FPC_HAS_TYPE_EXTENDED}
  lExt:=1;
  AssertTrue('Extended ArcSecH(1) is 0',ArcSecH(lExt)=0);
  lExt:=0;
  AssertTrue('Extended ArcSecH(0) is +Inf',ArcSecH(lExt)=Infinity);
  lExt:=1;
  lExt:=lExt-Ldexp(lExt,-64);
  AssertTrue('Extended ArcSecH(1-2^-64)',RelClose(ArcSecH(lExt),3.2927225399135962334e-10,1e-17));
  lExt:=1;
  lExt:=lExt-Ldexp(lExt,-40);
  AssertTrue('Extended ArcSecH(1-2^-40)',RelClose(ArcSecH(lExt),1.3486991523491201150e-6,1e-17));
  lExt:=0.5;
  AssertTrue('Extended ArcSecH(0.5)',RelClose(ArcSecH(lExt),1.3169578969248167086,1e-17));
  lExt:=1e-4000;
  AssertTrue('Extended ArcSecH(1e-4000)',RelClose(ArcSecH(lExt),9211.0335191567426814,1e-17));
{$endif}
end;


procedure TestArSinHArCosH;

var
  lZero, lNegZero: Double;
{$ifdef FPC_HAS_TYPE_EXTENDED}
  lExt: Extended;
{$endif}

begin
  CheckTable('ArSinH',@DoubleArSinH,ArSinHCases);
  CheckTable('ArCosH',@DoubleArCosH,ArCosHCases);

  lZero:=0;
  lNegZero:=-lZero;
  CheckSpecial('ArSinH',@DoubleArSinH,lZero,lZero);
  CheckSpecial('ArSinH',@DoubleArSinH,lNegZero,lNegZero);
  CheckSpecial('ArSinH',@DoubleArSinH,Infinity,Infinity);
  CheckSpecial('ArSinH',@DoubleArSinH,NegInfinity,NegInfinity);
  CheckNaN('ArSinH',@DoubleArSinH);
  CheckSpecial('ArCosH',@DoubleArCosH,Infinity,Infinity);
  CheckNaN('ArCosH',@DoubleArCosH);
  AssertTrue('ArcSinH(-1e300) equals ArSinH(-1e300)',ArcSinH(-1e300)=ArSinH(-1e300));
  AssertTrue('ArcCosH(1e300) equals ArCosH(1e300)',ArcCosH(1e300)=ArCosH(1e300));
{$ifdef FPC_HAS_TYPE_EXTENDED}
  lExt:=1e4000;
  AssertTrue('Extended ArSinH(1e4000)',SameValue(ArSinH(lExt),Extended(9211.0335191567426814),1e-12));
  AssertTrue('Extended ArSinH(-1e4000)',SameValue(ArSinH(-lExt),Extended(-9211.0335191567426814),1e-12));
  AssertTrue('Extended ArCosH(1e4000)',SameValue(ArCosH(lExt),Extended(9211.0335191567426814),1e-12));
  lExt:=1e-4000;
  AssertTrue('Extended ArSinH(1e-4000)',ArSinH(lExt)=lExt);
{$endif}
end;


procedure TestArTanHLnXP1;

var
  lZero, lNegZero, lValue: Double;

begin
  CheckTable('ArTanH',@DoubleArTanH,ArTanHCases);
  CheckTable('LnXP1',@DoubleLnXP1,LnXP1Cases);

  lZero:=0;
  lNegZero:=-lZero;
  CheckSpecial('ArTanH',@DoubleArTanH,lZero,lZero);
  CheckSpecial('ArTanH',@DoubleArTanH,lNegZero,lNegZero);
  CheckNaN('ArTanH',@DoubleArTanH);
  CheckNaN('ArcTanH',@DoubleArcTanH);
  CheckNaN('LnXP1',@DoubleLnXP1);
  CheckSpecial('LnXP1',@DoubleLnXP1,lZero,lZero);
  CheckSpecial('LnXP1',@DoubleLnXP1,Infinity,Infinity);
  AssertTrue('ArcTanH(0.5) equals ArTanH(0.5)',ArcTanH(0.5)=ArTanH(0.5));

  CheckRaises('ArTanH',@DoubleArTanH,1.0,'EZeroDivide');
  CheckRaises('ArTanH',@DoubleArTanH,-1.0,'EZeroDivide');
  CheckRaises('ArTanH',@DoubleArTanH,1.5,'EInvalidOp');
  CheckRaises('ArTanH',@DoubleArTanH,Infinity,'EInvalidOp');

  SetExceptionMask(exAllArithmeticExceptions);
  lValue:=ArTanH(1.0);
  AssertTrue('masked ArTanH(1) is +Inf',DoubleToBits(lValue)=DoubleToBits(Infinity));
  lValue:=ArTanH(-1.0);
  AssertTrue('masked ArTanH(-1) is -Inf',DoubleToBits(lValue)=DoubleToBits(NegInfinity));
  lValue:=ArTanH(1.5);
  AssertTrue('masked ArTanH(1.5) is NaN',IsNan(lValue));
  lValue:=LnXP1(-1.0);
  AssertTrue('masked LnXP1(-1) is -Inf',DoubleToBits(lValue)=DoubleToBits(NegInfinity));
end;


{ ---------------------------------------------------------------------
  Hypot
  ---------------------------------------------------------------------}

// Returns Hypot(aX,aY) rounded to Double, fails when it raises an exception
function CallHypot(aX, aY: Double; out aText: string): Double;

var
  lError: string;

begin
  aText:='Hypot('+FloatToStr(aX)+','+FloatToStr(aY)+')';
  lError:='';
  Result:=0;
  try
    Result:=Hypot(aX,aY);
  except
    on E: Exception do
      lError:=E.ClassName;
  end;
  AssertEquals(aText+' raises no exception','',lError);
end;


// Checks that Hypot(aX,aY) returns aExpected, comparing bit patterns
procedure CheckHypot(aX, aY, aExpected: Double);

var
  lValue: Double;
  lText: string;

begin
  lValue:=CallHypot(aX,aY,lText);
  AssertTrue(lText+'='+FloatToStr(lValue)+', expected '+FloatToStr(aExpected),DoubleToBits(lValue)=DoubleToBits(aExpected));
end;


// Checks that Hypot(aX,aY) is NaN
procedure CheckHypotNaN(aX, aY: Double);

var
  lValue: Double;
  lText: string;

begin
  lValue:=CallHypot(aX,aY,lText);
  AssertTrue(lText+'='+FloatToStr(lValue)+', expected NaN',IsNan(lValue));
end;


// Checks the infinite, NaN and zero arguments
procedure CheckHypotSpecial;

var
  lZero, lNegZero: Double;

begin
  CheckHypot(Infinity,Infinity,Infinity);
  CheckHypot(Infinity,NegInfinity,Infinity);
  CheckHypot(NegInfinity,NegInfinity,Infinity);
  CheckHypot(Infinity,NaN,Infinity);
  CheckHypot(NaN,NegInfinity,Infinity);
  CheckHypot(Infinity,5.0,Infinity);
  CheckHypot(-5.0,NegInfinity,Infinity);
  CheckHypot(0.0,Infinity,Infinity);
  CheckHypotNaN(NaN,5.0);
  CheckHypotNaN(5.0,NaN);
  CheckHypotNaN(NaN,NaN);
  CheckHypotNaN(NaN,0.0);
  CheckHypotNaN(0.0,NaN);
  lZero:=0;
  lNegZero:=-lZero;
  CheckHypot(lNegZero,lNegZero,lZero);
  CheckHypot(lZero,lZero,lZero);
end;


procedure TestHypot;

var
  i: Integer;
  lValue: Double;
  lText: string;
{$ifdef FPC_HAS_TYPE_EXTENDED}
  lExt: Extended;
{$endif}

begin
  for i:=Low(HypotCases) to High(HypotCases) do
    begin
    lValue:=CallHypot(BitsToDouble(HypotCases[i].x),BitsToDouble(HypotCases[i].y),lText);
    CheckUlp(lText,lValue,HypotCases[i].ref,2);
    end;
{$ifdef FPC_HAS_TYPE_EXTENDED}
  lExt:=1e4000;
  AssertTrue('Extended Hypot(1e4000,-1e4000)',SameValue(Hypot(lExt,-lExt),Extended(1.4142135623730950488e4000),Extended(1e3982)));
  lExt:=1e-4000;
  AssertTrue('Extended Hypot(1e-4000,1e-4000)',SameValue(Hypot(lExt,lExt),Extended(1.4142135623730950488e-4000),Extended(1e-4018)));
{$endif}
  CheckHypotSpecial;
  SetExceptionMask(exAllArithmeticExceptions);
  CheckHypotSpecial;
end;


{ ---------------------------------------------------------------------
  Ldexp and Frexp
  ---------------------------------------------------------------------}

procedure TestLdexp;

var
  i: Integer;
  lX, lValue: Double;
  lGot: QWord;

begin
  for i:=Low(DoubleCases) to High(DoubleCases) do
    begin
    lValue:=Ldexp(BitsToDouble(DoubleCases[i].x),DoubleCases[i].p);
    lGot:=DoubleToBits(lValue);
    AssertTrue(Format('Double Ldexp($%.16x,%d)=$%.16x, expected $%.16x',
      [DoubleCases[i].x,DoubleCases[i].p,lGot,DoubleCases[i].ref]),lGot=DoubleCases[i].ref);
    end;
  lX:=0;
  lX:=-lX;
  lValue:=Ldexp(lX,5);
  AssertTrue('Ldexp(-0,5) is -0',DoubleToBits(lValue)=QWord($8000000000000000));
  lX:=Infinity;
  AssertTrue('Ldexp(+Inf,-5000) is +Inf',Ldexp(lX,-5000)=Infinity);
  lX:=NaN;
  AssertTrue('Ldexp(NaN,3) is NaN',IsNan(Ldexp(lX,3)));
end;


procedure TestLdexpSingle;

var
  i: Integer;
  lX, lValue: Single;
  lGot: LongWord;

begin
  for i:=Low(SingleCases) to High(SingleCases) do
    begin
    Move(SingleCases[i].x,lX,SizeOf(lX));
    lValue:=Ldexp(lX,SingleCases[i].p);
    Move(lValue,lGot,SizeOf(lGot));
    AssertTrue(Format('Single Ldexp($%.8x,%d)=$%.8x, expected $%.8x',
      [SingleCases[i].x,SingleCases[i].p,lGot,SingleCases[i].ref]),lGot=SingleCases[i].ref);
    end;
end;


{$ifdef FPC_HAS_TYPE_EXTENDED}
procedure TestLdexpExtended;

var
  lOne, lHalf, lTwo, lX: Extended;

begin
  lOne:=1;
  lHalf:=0.5;
  lTwo:=2;
  AssertTrue('Extended Ldexp(1,-16400)',Ldexp(lOne,-16400)=IntPower(lHalf,16400));
  AssertTrue('Extended Ldexp(Ldexp(1,-8000),15000)',Ldexp(Ldexp(lOne,-8000),15000)=IntPower(lTwo,7000));
  AssertTrue('Extended Ldexp(Ldexp(1,8000),-15000)',Ldexp(Ldexp(lOne,8000),-15000)=IntPower(lHalf,7000));
  AssertTrue('Extended Ldexp(1,-16445) is the smallest subnormal',Ldexp(lOne,-16445)=IntPower(lHalf,16445));
  AssertTrue('Extended Ldexp(1,-16446) is 0',Ldexp(lOne,-16446)=0);
  lX:=1.5;
  AssertTrue('Extended Ldexp(1.5,-16446) is the smallest subnormal',Ldexp(lX,-16446)=IntPower(lHalf,16445));
  AssertTrue('Extended Ldexp(1.5,-16447) is 0',Ldexp(lX,-16447)=0);
  lX:=lOne-Ldexp(lOne,-64);
  AssertTrue('Extended Ldexp(1-2^-64,-16382) is the smallest normal',Ldexp(lX,-16382)=IntPower(lHalf,16382));
  AssertTrue('Extended Ldexp(1,16384) is +Inf',Ldexp(lOne,16384)=Infinity);
end;


{$if sizeof(extended) <> sizeof(double)}
procedure TestLdexpExtendedFormat;

var
  lX, lValue: Extended;
  lPower: Integer;

begin
  SetExceptionMask(exAllArithmeticExceptions);
  lX:=6.72420628622418701216e-4932;
  for lPower:=-3 to 3 do
    begin
    lValue:=Ldexp(lX,lPower);
    AssertTrue(Format('Ldexp(6.7242e-4932,%d) has a well-formed exponent and integer bit',[lPower]),
      (TExtended80Rec(lValue).Exp=0)=(TExtended80Rec(lValue).Frac shr 63=0));
    end;
end;
{$endif}
{$endif FPC_HAS_TYPE_EXTENDED}


{$push}
{$EXCESSPRECISION OFF}

// Frexp by repeated multiplication or division, for a finite aX or NaN
procedure ReferenceFrexp(aX: Float; out aMantissa: Float; out aExponent: Integer);

begin
  aExponent:=0;
  if aX<>0 then
    if Abs(aX)<0.5 then
      repeat
        aX:=aX*2;
        Dec(aExponent);
      until Abs(aX)>=0.5
    else
      while Abs(aX)>=1 do
        begin
        aX:=aX/2;
        Inc(aExponent);
        end;
  aMantissa:=aX;
end;


// Checks Frexp and Ldexp of aX for a floating point type
generic procedure CheckFrexpLdexp<T>(const aType: string; aX: T);

const
  Powers: array[0..4] of Integer = (-10, -1, 0, 1, 10);

var
  lMantissa: Float;
  lGotMantissa, lExpected, lGot: T;
  lExponent, lGotExponent, i: Integer;
  lText: string;

begin
  lGotMantissa:=-12345;
  lGotExponent:=-12345;
  Frexp(aX,lGotMantissa,lGotExponent);
  if not IsInfinite(aX) then
    begin
    WriteStr(lText,aType,' Frexp(',aX,')');
    ReferenceFrexp(aX,lMantissa,lExponent);
    AssertTrue(lText+' mantissa',(IsNan(lMantissa) and IsNan(lGotMantissa)) or SameValue(lMantissa,lGotMantissa,1e-4));
    AssertEquals(lText+' exponent',lExponent,lGotExponent);
    end;
  for i:=0 to High(Powers) do
    begin
    WriteStr(lText,aType,' Ldexp(',aX,',',Powers[i],')');
    lExpected:=aX*IntPower(2.0,Powers[i]);
    lGot:=Ldexp(aX,Powers[i]);
    AssertTrue(lText,(IsNan(lExpected) and IsNan(lGot)) or (lExpected=lGot));
    end;
end;


// Checks special, subnormal and normal values of a floating point type
generic procedure CheckFrexpLdexpType<T>(const aType: string; aMinSubnormal, aMaxSubnormal, aMinNormal, aMaxNormal: T);

var
  lValues: array[0..15] of T;
  i: Integer;

begin
  lValues[0]:=NaN;
  lValues[1]:=Infinity;
  lValues[2]:=NegInfinity;
  lValues[3]:=aMinSubnormal;
  lValues[4]:=2*aMinSubnormal;
  lValues[5]:=3*aMinSubnormal;
  lValues[6]:=5*aMinSubnormal;
  lValues[7]:=aMaxSubnormal/5;
  lValues[8]:=aMaxSubnormal/1.5;
  lValues[9]:=aMaxSubnormal;
  lValues[10]:=-Pi;
  lValues[11]:=Exp(6);
  lValues[12]:=aMinNormal;
  lValues[13]:=3*aMinNormal;
  lValues[14]:=aMaxNormal/3;
  lValues[15]:=aMaxNormal;
  for i:=0 to High(lValues) do
    specialize CheckFrexpLdexp<T>(aType,lValues[i]);
end;


procedure TestFrexpLdexp;

begin
  SetExceptionMask(exAllArithmeticExceptions);
  specialize CheckFrexpLdexpType<Single>('Single',1.4012984643e-45,1.1754942107e-38,MinSingle,MaxSingle);
  specialize CheckFrexpLdexpType<Double>('Double',4.9406564584124654e-324,2.2250738585072009e-308,MinDouble,MaxDouble);
{$if sizeof(extended) <> sizeof(double)}
  specialize CheckFrexpLdexpType<Extended>('Extended',3.64519953188247460253e-4951,3.36210314311209350590e-4932,
    3.36210314311209350626e-4932,1.18973149535723176502e+4932);
{$endif}
end;

{$pop}


procedure RegisterTests;

var
  P, S: PSuite;

begin
  P:=EnsureSuite('Math');
  S:=AddSuite('Hyperbolic',P);
  AddTest('TanH',@TestTanH,S);
  AddTest('SecHCscH',@TestSecHCscH,S);
  AddTest('ArcCscH',@TestArcCscH,S);
  AddTest('ArcCotH',@TestArcCotH,S);
  AddTest('ArcSecH',@TestArcSecH,S);
  AddTest('ArSinHArCosH',@TestArSinHArCosH,S);
  AddTest('ArTanHLnXP1',@TestArTanHLnXP1,S);
  S:=AddSuite('Exponent',P);
  AddTest('Hypot',@TestHypot,S);
  AddTest('Ldexp',@TestLdexp,S);
  AddTest('LdexpSingle',@TestLdexpSingle,S);
{$ifdef FPC_HAS_TYPE_EXTENDED}
  AddTest('LdexpExtended',@TestLdexpExtended,S);
{$if sizeof(extended) <> sizeof(double)}
  AddTest('LdexpExtendedFormat',@TestLdexpExtendedFormat,S);
{$endif}
{$endif FPC_HAS_TYPE_EXTENDED}
  AddTest('FrexpLdexp',@TestFrexpLdexp,S);
end;


initialization
  RegisterTests;
end.
