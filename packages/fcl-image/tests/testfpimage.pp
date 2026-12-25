{ %CONFIGFILE=fpcunit-console-defaults.ini testdefaults.ini }
{ %FILES=../examples/cmyk.jpg=cmyk.jpg ../examples/float-tiff.tif=float-tiff.tif ../examples/DejaVuLGCSans.ttf=DejaVuLGCSans.ttf }
{
    Console test runner for fcl-image.
    See the file COPYING.FPC, included in this distribution, for details.
}
program testfpimage;

{$mode objfpc}{$H+}
{$IFDEF UNICODERTL}
{$modeswitch unicodestrings}
{$ENDIF}

uses
{$IFDEF UNIX}
{$IFDEF FPC_DOTTEDUNITS}
  UnixApi.CThreads,
{$ELSE}
  cthreads,
{$ENDIF}
{$IFDEF UNICODERTL}
  cwstring,
{$ENDIF}
{$ENDIF}
{$IFDEF FPC_DOTTEDUNITS}
  FpcUnit.Runners.Console,
{$ELSE}
  consoletestrunner,
{$ENDIF}
  fpimgtests,
  utccolor, utcpalette, utcmemimage, utccompactimg, utchandlers,
  utcbmp, utcpng, utctga, utcpcx, utcpnm, utcxpm, utcqoi, utcico, utcframes, utcapng, utcwebp, utcmetadata, utcpampfm, utchdr, utcdds,
{$IF defined(darwin) or defined(win32) or defined(win64) or defined(linux) or defined(freebsd) or defined(netbsd)
  or defined(openbsd)}
  utcheif,
{$ENDIF}
  utcjpeg, utctiff, utcpsd, utcxwd,
  utccanvas, utcpscanvas, utcinterp, utcgauss, utcquantize,
  utccolorspace, utcmisc, utcqrcode, utcbarcodedraw,
{$IF defined(linux) or defined(darwin) or defined(freebsd) or defined(openbsd) or defined(netbsd)
  or defined(solaris) or defined(haiku) or defined(beos) or defined(aix) or defined(dragonfly)
  or defined(android) or defined(iphonesim) or defined(ios) or defined(win32) or defined(win64)}
  utcftfont,
{$ENDIF}
  utcbarcodes, utcgifwrite, utcgifread;

var
  Application: TTestRunner;

begin
  DefaultFormat := fPlain;
  DefaultRunAllTests := True;
  Application := TTestRunner.Create(nil);
  try
    Application.Initialize;
    Application.Title := 'fcl-image test runner';
    Application.Run;
  finally
    Application.Free;
  end;
end.
