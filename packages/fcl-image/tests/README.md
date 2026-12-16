# fcl-image tests

One fpcunit console runner, `testfpimage`, contains all tests. 

Each area is a separate suite.

## Build and run

From `packages/fcl-image`:

```sh
sh tests/build.sh
tests/build/testfpimage -a
tests/build/testfpimage --suite=png
```

* `tests/build.sh` compiles the runner and the fcl-image sources from `src`
  with range, overflow, I/O and stack checks and with heaptrc, into `tests/build`.
* The other packages come from the installed units. 
* Extra arguments are passed to `fpc`, e.g. `sh tests/build.sh -dFPIMAGE_KNOWNISSUES`,
  or `sh tests/build.sh -Cr- -Co-` for a build without range and overflow checks.

The Lazarus project `tests/testfpimage.lpi` builds the same runner.

## Suites

| Suite | Unit | Covers |
|---|---|---|
| color | utccolor.pp | TFPColor routines, AlphaBlend, CalculateGray, HTML colours, colour constants |
| palette | utcpalette.pp | TFPPalette and the standard palettes |
| memimage | utcmemimage.pp | TFPMemoryImage: size, pixels, palette mode, Assign, extra, resolution |
| compactimg | utccompactimg.pp | the TFPCompactImg* classes and GetMinimumFPCompactImg |
| handlers | utchandlers.pp | reader and writer registry, format detection, load and save by name |
| bmp | utcbmp.pp | BMP at every depth, RLE, headers, streams, hand-built variants |
| png | utcpng.pp | PNG writer options and chunks; reader against an independent encoder (filters, Adam7, depths, tRNS) |
| tga | utctga.pp | TARGA round trips, header, every image type, origin, depth and RLE |
| pcx | utcpcx.pp | PCX round trips, compression, header, 1/4/8/24-bit files |
| pnm | utcpnm.pp | PBM/PGM/PPM binary and text, 16-bit samples, depth guessing |
| xpm | utcxpm.pp | XPM colour sizes, code lengths, transparency, hand-written files |
| qoi | utcqoi.pp | QOI round trips; writer against a decoder from the specification; every operation |
| jpeg | utcjpeg.pp | JPEG quality floors, scaling, EXIF orientation, resolution, CMYK example |
| tiff | utctiff.pp | TIFF writer round trips; reader on hand-built files (byte orders, compressions, tiles, planar, orientations) |
| psd | utcpsd.pp | PSD reader on hand-built files of every mode and depth |
| xwd | utcxwd.pp | XWD reader on hand-built files of every depth and byte order |
| canvas | utccanvas.pp | drawing on TFPImageCanvas: lines, rectangles, ellipses, polygons, flood fill, pen modes, patterns, clipping, copying, gradients, transformations |
| pscanvas | utcpscanvas.pp | PostScript document structure and operators |
| ftfont | utcftfont.pp | FreeType text on a canvas (ignored when libfreetype is missing) |
| colorspace | utccolorspace.pp | fpcolorspace conversions against reference values |
| misc | utcmisc.pp | clipping, CRC, byte swapping, units of measure, paper sizes |
| qrcode | utcqrcode.pp | QR code generation and drawing |
| barcodedraw | utcbarcodedraw.pp | drawing barcodes on an image |
| interp | utcinterp.pp | StretchDraw with every interpolation |
| blur | utcgauss.pp | Gaussian blur |
| quantize | utcquantize.pp | colour quantizers, ditherers, colour hash |
| TTestBarcodes | utcbarcodes.pas | fpbarcode encodings |
| gifwrite, gifread | utcgifwrite.pp, utcgifread.pp | GIF writer and multi-frame reader |

Conventions regading fcl-imageo: 
- rectangles follow the canvas property RectangleMode 
  (the canvas tests use rmExclude, TTestCanvasRectangleMode covers both).
- lines include both end points. 
- The 16 pen modes follow the raster operations of GDI; 
- the most significant bit of a pattern is the leftmost pixel; 
- gray conversions store the luma; 
- readers start at the stream position and stop at the end of the image; 
- errors of readers and writers are FPImageException descendants.

## Test data

* The tests generate their images in memory, or build the bytes of a file by hand for variants that cannot be produced by the writer. 
* The PNG, QOI and TIFF tests also have small encoders or decoders of their own as an independent reference. 
* Three files of `examples` are read: `cmyk.jpg`, `float-tiff.tif` and `DejaVuLGCSans.ttf`.
* run the tests from `packages/fcl-image` or from `tests`.

## Known issues

Tests for defects that are known but not yet fixed are compiled only with `-dFPIMAGE_KNOWNISSUES`, so that the default run stays green.
(currently none are left, that is why the testsuite was created)
