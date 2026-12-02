#!/bin/bash
set -eu

# If you want to run the test with another deskew executable just pass it as
# a parameter e.g. "runtests.sh deskew-arm"
DESKEW=${1:-deskew}
echo "Using '$DESKEW' executable"

# Help only
./$DESKEW -h
# Output given as a new directory (ends with /): deskewed image is TestOut/ToDir/2.png.
# Creates TestOut too, the following cases rely on it existing.
./$DESKEW -o TestOut/ToDir/ ../TestImages/2.png
# Auto (Otsu) threshold and max skew angle, output to existing directory: TestOut/2.png
./$DESKEW -t a -a 10 -o TestOut ../TestImages/2.png
# Max skew angle only
./$DESKEW -a 10 -o TestOut ../TestImages/3.png
# Output directory only
./$DESKEW -o TestOut ../TestImages/4.png
# Lanczos resampling filter
./$DESKEW -q lanczos -a 10 -o TestOut ../TestImages/5.png
# JPEG in and out, crop the result to the input size
./$DESKEW -g c -o TestOut ../TestImages/F1550.jpg
# Explicit threshold level
./$DESKEW -t 128 -o TestOut/Oute2.png ../TestImages/2.png
# Explicit threshold level, JPEG
./$DESKEW -t 180 -o TestOut/OuteF1550.jpg ../TestImages/F1550.jpg
# Nearest neighbor filter and RGB background color
./$DESKEW -q nearest -b 00FFFF -o TestOut/Outb5.png ../TestImages/5.png
# Skew detection only inside a content rectangle (pixels)
./$DESKEW -r 214,266,933,1040 -o TestOut/Outr4.png ../TestImages/4.png
# Skew detection only outside page margins (horizontal and vertical, in % of page size)
./$DESKEW -m 15,10,% -o TestOut/Outm4.png ../TestImages/4.png
# Many options combined: threshold, max angle, ARGB background, content rectangle, stats and params dump
./$DESKEW -t 100 -a 11 -b aa55cc -r 314,366,833,940 -s sp -o TestOut/Outs4.png ../TestImages/4.png
# Forced 1-bit output format
./$DESKEW -f b1 -o TestOut/Outf2.png ../TestImages/2.png
# Forced 32-bit RGBA output with semi-transparent background
./$DESKEW -f rgba32 -b 40ff00ff -o TestOut/Outa6.png ../TestImages/6.png
# Forced 8-bit grayscale output with gray background, timings
./$DESKEW -f g8 -b 77 -s t -o TestOut/Outg6.png ../TestImages/6.png
# Detect only: prints skew angle within margined area, no output image, work image
# saved to TestOut/5.work.png (output given as a directory)
./$DESKEW -g d -m 5,2,% -s w -o TestOut/ ../TestImages/5.png
# Skew below the skip limit: deskewing is skipped and the input is copied as is
./$DESKEW -a 5 -l 2 -o TestOut/OutlF1550.jpg ../TestImages/F1550.jpg
# Coarse angle step, margins in millimeters with DPI given by the user, work image saved
./$DESKEW -d 0.5 -p 300 -m 10,mm -s w -o TestOut/Outdp3.png ../TestImages/3.png
# Skew detection only inside automatically found content area, detection stats
./$DESKEW -r auto -s s -o TestOut/Outra3.png ../TestImages/3.png
# Blank page with a gray frame: nothing to detect, deskewing is skipped and the input is copied as is
./$DESKEW -o TestOut/OutBlank.png ../TestImages/blank.png
# Blank page again, rotation is forced even though the detected angle is not reliable
./$DESKEW -g f -o TestOut/OutBlankForced.png ../TestImages/blank.png
# Skew below the skip limit but the rotation is forced
./$DESKEW -g f -l 5 -o TestOut/OutForced5.png ../TestImages/5.png
# JSON report to standard output: text goes to standard error then
./$DESKEW -s j -o TestOut/OutJson3.png ../TestImages/3.png > TestOut/OutJson3.json
# JSON report to a file next to the output: TestOut/OutJsonFile3.png.json
./$DESKEW -s r -o TestOut/OutJsonFile3.png ../TestImages/3.png
# Both reports in detect only mode: the file is named after the output that would be written
./$DESKEW -s jr -g d -o TestOut/OutJsonDetect5.png ../TestImages/5.png > TestOut/OutJsonDetect5.json
# Libraries used for zlib, JPEG, TIFF and WebP (shared libraries or the built in Pascal codecs)
./$DESKEW -s l -g d ../TestImages/F1550.jpg
# Report and work image into a new directory in detect only mode: TestOut/Reports/3.png.json, 3.work.png
./$DESKEW -s rw -g d -o TestOut/Reports/ ../TestImages/3.png
# Debug output of the detection: TestOut/OutDebug1.hough.png, .lines.png (shrunk, page over 4000 px),
# .debug.json; max angle over 20 (distance along the axis), found content area
./$DESKEW -a 30 -r auto -s h -o TestOut/OutDebug1.png ../TestImages/1big.png

# Binary LZW TIFF in and out, default compression (LZW)
./$DESKEW -t a -a 5 -o TestOut/Out1.tif ../TestImages/1-lzw.tif
# JPEG compression requested explicitly for a non-JPEG input, output must be JPEG-compressed
./$DESKEW -b DD -c j95,tjpeg -o TestOut/Out1-lzw-to-jpeg.tif ../TestImages/1-lzw.tif
# Compression "as input": CCITT G4 input stays G4 (bilevel output)
./$DESKEW -t 128 -c tinput -o TestOut/Out1-g4.tif ../TestImages/1-g4.tif
# Compression "as input": JPEG input stays JPEG (lossy recompression is accepted here)
./$DESKEW -b DD -c tinput -o TestOut/Out-tiff-jpeg-also-jpeg.tif ../TestImages/tiff-jpeg.tif
# Compression "as input, lossless only": JPEG input gets LZW instead
./$DESKEW -c tinput-lossless -o TestOut/Out-tiff-jpeg-to-lzw.tif ../TestImages/tiff-jpeg.tif
# Explicit Deflate compression and red background
./$DESKEW -b FF0000 -c tdeflate -o TestOut/Out1-deflate.tif ../TestImages/1-lzw.tif
# Forced 1-bit output, TIFF writer picks CCITT G4 for it
./$DESKEW -f b1 -o TestOut/Out1-b1.tif ../TestImages/1-lzw.tif

echo
echo TESTS PASSED!