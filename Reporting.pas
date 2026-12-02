{
  Deskew
  by Marek Mauder
  https://galfar.vevb.net/deskew
  https://github.com/galfar/deskew
  - - - - -
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at https://mozilla.org/MPL/2.0/.
}

{ What Deskew tells about a run besides the output image: text for the user,
  JSON report, work image. MainUnit collects what happened in TDeskewReport
  and calls the procedures here. }
unit Reporting;

{$I ImagingOptions.inc}

interface

uses
  Types,
  ImagingClasses,
  CmdLineOptions,
  RotationDetector;

type
  // Steps of the processing that are timed, in the order they run
  TTimedStep = (tsLoad, tsGrayConversion, tsThresholding, tsContentDetection, tsSkewDetection,
    tsDebugOutput, tsWorkImage, tsFormatConversion, tsRotation, tsSave);
  TFileNameArray = array of string;

  // What happened with the output file
  TOutputWritten = (
    // No output file: detect only mode or an error
    owNone,
    // Image was changed and saved in the output file format
    owSaved,
    // Image was not changed, input file was copied as it is
    owCopied
  );

  // What is known about the current run, collected along the way for JSON report
  TDeskewReport = record
    StartTime: Int64;
    ParamsValid: Boolean;
    InputLoaded: Boolean;
    InputWidth, InputHeight: Integer;
    InputFormat: string;
    // Print resolution of the input (after the override), zero when not known
    DpiX, DpiY: Double;
    DetectionDone: Boolean;
    Threshold: Integer;
    HasContent: Boolean;
    // Content area found in the image and the area where the skew was detected
    ContentRect, DetectionRect: TRect;
    SkewAngle: Double;
    Stats: TCalcSkewAngleStats;
    Rotated: Boolean;
    OutputWritten: TOutputWritten;
    OutputWidth, OutputHeight: Integer;
    OutputFormat: string;
    // TIFF compression scheme asked from the TIFF writer for the output
    // ("as input" resolved), -1 when the default of the writer is used
    TiffCompression: Integer;
    // Full path of the work image when it was saved (-s w)
    WorkImageFile: string;
    // Full paths of the debug output files that were saved (-s h)
    DebugFiles: TFileNameArray;
    // In microseconds, negative for steps that did not run. Steps that run
    // more than once (thresholding with -r auto, format conversions) are summed.
    Timings: array[TTimedStep] of Int64;
    ErrorMessage: string;
  end;

  PTextFile = ^Text;

  // Where things are in the Hough debug image. The score plot is at the top
  // (rows 0..PlotHeight - 1), the accumulator below it from AccumulatorTop:
  // angles in columns, distances in rows. Image is scaled vs the real accumulator so:
  // several angles can share a column and several distances a row
  // (the most votes of them is shown), an angle can also get several columns
  // (images are at least HoughMinWidth wide).
  THoughImageLayout = record
    AnglesPerColumn, ColumnsPerAngle: Integer;
    // Accumulator distance index of the first row (distances without any
    // votes at the top and bottom are left out)
    FirstDistance: Integer;
    DistancesPerRow: Integer;
    // Size of the accumulator part
    Columns, Rows: Integer;
    PlotHeight, AccumulatorTop: Integer;
    Width, Height: Integer;
  end;

const
  SDetectionOutcomes: array[TSkewDetectionOutcome] of string = (
    'detected', 'no content', 'low confidence', 'at range limit');
  SDetectionOutcomeReasons: array[TSkewDetectionOutcome] of string = (
    '',
    'no content to detect the skew from (blank page?)',
    'no dominant direction of text lines found within the max angle',
    'skew seems to be larger than the max angle (it can be raised with "-a")');

  STimedSteps: array[TTimedStep] of string = (
    'Load input file', 'Convert to grayscale', 'Auto thresholding', 'Content detection',
    'Skew detection', 'Save debug output', 'Save work image', 'Convert pixel format', 'Rotate image',
    'Save output file');

  // Names used in JSON report
  SJsonTimedSteps: array[TTimedStep] of string = (
    'load', 'grayConversion', 'thresholding', 'contentDetection', 'skewDetection',
    'debugOutput', 'workImage', 'formatConversion', 'rotation', 'save');

  SJsonDetectionOutcomes: array[TSkewDetectionOutcome] of string = (
    'detected', 'noContent', 'lowConfidence', 'atRangeLimit');
  SJsonOutputWritten: array[TOutputWritten] of string = ('none', 'saved', 'copied');

    // Limits of the debug images (pixels)
  HoughMinWidth = 800;
  HoughMaxWidth = 4000;
  HoughMaxRows = 2000;
  HoughPlotHeight = 200;
  LinesImageMaxSide = 4000;

var
  // Where all the text for the user is written to. It is standard output unless
  // it is taken by JSON report: nothing but the report can be written there then.
  // Never use WriteLn without it.
  Log: PTextFile;

// Report with nothing known yet, start timestamp of the run is "right now"
procedure InitReport(var Report: TDeskewReport);

// Comma separated lists of the file formats that can be loaded and saved
// in the order of Imaging's format list
procedure GetSupportedFileFormats(out InputFormats, OutputFormats: string);

// Integer with thousands separators, right aligned to Width (0 = no alignment)
function FormatNiceNumber(const X: Int64; Width : Integer = 16): string;

// Libraries Imaging uses for zlib, JPEG, TIFF and WebP in this run
procedure WriteLibraries;

// Stats of the skew detection (-s s), ContentRect is the content area found (if HasContent)
procedure WriteDetectionStats(const Stats: TCalcSkewAngleStats; HasContent: Boolean;
  const ContentRect: TRect);

// Saves what the detection saw (-s w): WorkImage thresholded inside DetectionRect,
// framed red, found content area (if HasContent) framed green. WorkImage is changed
// on the way (it is not needed anymore then). Raises an exception when it cannot be saved.
procedure SaveWorkImage(WorkImage: TSingleImage; Threshold: Integer; const DetectionRect: TRect;
  HasContent: Boolean; const ContentRect: TRect; const FileName: string);

// Layout of the Hough debug image for the accumulator of Details
function CalcHoughImageLayout(const Details: TSkewDetectionDetails): THoughImageLayout;
// X coordinate of an angle (degrees) in the Hough debug image, middle of its column(s)
function HoughImageAngleToX(const Details: TSkewDetectionDetails; const Layout: THoughImageLayout;
  Angle: Double): Double;
// Where the line crosses the edges of the detection area of Details (in image coordinates,
// through the middle of its distance range). Left and right edges for lines closer to
// horizontal, top and bottom otherwise.
procedure GetSkewLineEnds(const Details: TSkewDetectionDetails; const Line: TSkewLine;
  out X1, Y1, X2, Y2: Double);

// Saves what the skew detection worked with (-s h):
// - HoughFile: score of the angles (plot at the top: tolerance band around the peak light green,
//   peak angle green, resulting skew angle blue, zero gray) and the accumulator below it
//   (log of votes; strongest lines circled, green when used for the result, red otherwise),
// - LinesFile: WorkImage (grayscale, lightened) with the strongest lines in the same colors,
//   frames inside the detection area (blue) and around found content (if HasContent, orange)
//   like in the work image; downscaled
//   when larger than LinesImageMaxSide,
// - JsonFile: numbers behind them.
// Full names of the saved files are added to Files. Raises an exception when a file
// cannot be saved (and deletes it).
procedure SaveDebugOutput(const Details: TSkewDetectionDetails; WorkImage: TSingleImage;
  HasContent: Boolean; const ContentRect: TRect; const HoughFile, LinesFile, JsonFile: string;
  var Files: TFileNameArray);

function BuildJsonReport(const Report: TDeskewReport; Options: TCmdLineOptions;
  const AppVersion: string): string;
// Writes JSON report where the user wants it: standard output, file, or both.
// Both get the same text. When the file cannot be written the error goes into Report.
procedure WriteReports(var Report: TDeskewReport; Options: TCmdLineOptions;
  const AppVersion: string);

implementation

uses
  SysUtils,
  Classes,
  Math,
  ImagingTypes,
  Imaging,
  ImagingUtility,
  ImagingCanvases,
  Utils,
  ImageUtils;

// Writes the text as it is (ASCII) to a new file, folders are made when needed
procedure WriteTextFile(const FileName, Text: string);
var
  FileData: AnsiString;
  Stream: TFileStream;
begin
  FileData := AnsiString(Text);
  EnsureOutputLocation(FileName);
  Stream := TFileStream.Create(FileName, fmCreate);
  try
    if FileData <> '' then
      Stream.WriteBuffer(FileData[1], Length(FileData));
  finally
    Stream.Free;
  end;
end;

procedure InitReport(var Report: TDeskewReport);
var
  Step: TTimedStep;
begin
  Report.StartTime := GetTimeMicroseconds;
  Report.ParamsValid := False;
  Report.InputLoaded := False;
  Report.InputFormat := '';
  Report.DpiX := 0;
  Report.DpiY := 0;
  Report.DetectionDone := False;
  Report.Rotated := False;
  Report.OutputWritten := owNone;
  Report.OutputFormat := '';
  Report.TiffCompression := -1;
  Report.WorkImageFile := '';
  SetLength(Report.DebugFiles, 0);
  Report.ErrorMessage := '';
  for Step := Low(TTimedStep) to High(TTimedStep) do
    Report.Timings[Step] := -1;
end;

procedure GetSupportedFileFormats(out InputFormats, OutputFormats: string);
var
  I: Integer;
  Fmt: TImageFileFormat;
  Ext: string;
begin
  InputFormats := '';
  OutputFormats := '';

  for I := 0 to GetFileFormatCount - 1 do
  begin
    Fmt := GetFileFormatAtIndex(I);
    Ext := Fmt.Extensions[0];

    // PAM and PFM still work but are not listed (not scan formats)
    // and Imaging cannot leave it out without the other PNM formats
    if SameText(Ext, 'pam') or SameText(Ext, 'pfm') then
      Continue;

    // More common monikers
    if SameText(Ext, 'jpg') then
      Ext := 'JPEG';
    if SameText(Ext, 'tif') then
      Ext := 'TIFF';
    Ext := UpperCase(Ext);

    // Not every format can be both loaded and saved (WebP is input only)
    if Fmt.CanLoad then
      InputFormats := InputFormats + Iff(InputFormats <> '', ', ', '') + Ext;
    if Fmt.CanSave then
      OutputFormats := OutputFormats + Iff(OutputFormats <> '', ', ', '') + Ext;
  end;
end;

function FormatNiceNumber(const X: Int64; Width : Integer = 16): string;
var
  FmtStr: string;
begin
  if Width = 0 then
    FmtStr := '%.0n'
  else
    FmtStr := '%' + IntToStr(Width) + '.0n';
  Result := Format(FmtStr, [X * 1.0], GetFormatSettingsForFloats);
end;

procedure WriteLibraries;
var
  Libraries: TImagingLibraryInfos;
  I: Integer;
begin
  Libraries := GetImagingLibraries;
  WriteLn(Log^, 'Imaging libraries:');
  for I := 0 to High(Libraries) do
    WriteLn(Log^, '  ', Libraries[I].Name + ':', '':6 - Length(Libraries[I].Name), Libraries[I].Description);
  WriteLn(Log^);
end;

procedure WriteDetectionStats(const Stats: TCalcSkewAngleStats; HasContent: Boolean;
  const ContentRect: TRect);
begin
  WriteLn(Log^, 'Skew detection stats:');
  WriteLn(Log^, '  content area:       ', Iff(HasContent, RectToStr(ContentRect), 'none'):16);
  WriteLn(Log^, '  pixel count:        ', FormatNiceNumber(Stats.PixelCount));
  WriteLn(Log^, '  tested pixels:      ', FormatNiceNumber(Stats.TestedPixels));
  WriteLn(Log^, '  accumulator size:   ', FormatNiceNumber(Stats.AccumulatorSize));
  WriteLn(Log^, '  accumulated counts: ', FormatNiceNumber(Stats.AccumulatedCounts));
  WriteLn(Log^, '  best count:         ', FormatNiceNumber(Stats.BestCount));
  WriteLn(Log^, '  peak angle:         ', Stats.PeakAngle:16:3);
  WriteLn(Log^, '  lines at peak:      ', FormatNiceNumber(Stats.LinesAtPeak));
  WriteLn(Log^, '  sharpness:          ', Stats.Sharpness:16:3);
  WriteLn(Log^, '  confidence:         ', Stats.Confidence:16:3);
  WriteLn(Log^, '  outcome:            ', SDetectionOutcomes[Stats.Outcome]:16);
end;

procedure SaveWorkImage(WorkImage: TSingleImage; Threshold: Integer; const DetectionRect: TRect;
  HasContent: Boolean; const ContentRect: TRect; const FileName: string);
const
  DetectionAreaColor = $FFFF0000;
  ContentAreaColor = $FF00C000;
var
  Thickness: Integer;
  BinarizeRect: TRect;
begin
  // What the detection saw (thresholded) with frames inside the detection area and around the content
  BinarizeRect := DetectionRect;
  BinarizeImage(WorkImage.ImageDataPointer^, Threshold, @BinarizeRect);
  WorkImage.Format := ifR8G8B8;
  Thickness := Max(2, Max(WorkImage.Width, WorkImage.Height) div 500);
  DrawRectFrame(WorkImage.ImageDataPointer^, DetectionRect, Thickness, DetectionAreaColor, False);
  if HasContent then
    DrawRectFrame(WorkImage.ImageDataPointer^, ContentRect, Thickness, ContentAreaColor, True);

  WriteLn(Log^, 'Saving work image (', FileName, ') ...');
  EnsureOutputLocation(FileName);
  try
    if not WorkImage.SaveToFile(FileName) then
      raise Exception.Create('Could not save work image: ' + FileName);
  except
    SysUtils.DeleteFile(FileName);
    raise;
  end;
end;

function CeilDiv(Value, Divisor: Integer): Integer;
begin
  Result := (Value + Divisor - 1) div Divisor;
end;

function CalcHoughImageLayout(const Details: TSkewDetectionDetails): THoughImageLayout;
var
  AngleIndex, DistanceIndex, First, Last: Integer;
  Base: NativeInt;
begin
  // Rows of distances without votes at the top and bottom are left out. Only the
  // distances outside of the range found so far need to be looked at.
  First := Details.DistanceCount;
  Last := -1;
  for AngleIndex := 0 to Details.AngleCount - 1 do
  begin
    Base := NativeInt(AngleIndex) * Details.DistanceCount;
    DistanceIndex := 0;
    while (DistanceIndex < First) and (Details.Accumulator[Base + DistanceIndex] = 0) do
      Inc(DistanceIndex);
    if DistanceIndex < First then
      First := DistanceIndex;
    DistanceIndex := Details.DistanceCount - 1;
    while (DistanceIndex > Last) and (Details.Accumulator[Base + DistanceIndex] = 0) do
      Dec(DistanceIndex);
    if DistanceIndex > Last then
      Last := DistanceIndex;
  end;
  if Last < First then
  begin
    // No votes at all
    First := 0;
    Last := 0;
  end;

  Result.FirstDistance := First;
  Result.DistancesPerRow := CeilDiv(Last - First + 1, HoughMaxRows);
  Result.Rows := CeilDiv(Last - First + 1, Result.DistancesPerRow);

  if Details.AngleCount >= HoughMinWidth then
  begin
    Result.ColumnsPerAngle := 1;
    Result.AnglesPerColumn := CeilDiv(Details.AngleCount, HoughMaxWidth);
    Result.Columns := CeilDiv(Details.AngleCount, Result.AnglesPerColumn);
  end
  else
  begin
    Result.AnglesPerColumn := 1;
    Result.ColumnsPerAngle := CeilDiv(HoughMinWidth, Max(1, Details.AngleCount));
    Result.Columns := Details.AngleCount * Result.ColumnsPerAngle;
  end;

  Result.PlotHeight := HoughPlotHeight;
  // A few rows between the plot and the accumulator
  Result.AccumulatorTop := Result.PlotHeight + 4;
  Result.Width := Max(1, Result.Columns);
  Result.Height := Result.AccumulatorTop + Result.Rows;
end;

function HoughImageAngleToX(const Details: TSkewDetectionDetails; const Layout: THoughImageLayout;
  Angle: Double): Double;
var
  Index: Double;
begin
  Index := (Angle - Details.AngleStart) / Details.AngleStep;
  Result := (Index + 0.5) * Layout.ColumnsPerAngle / Layout.AnglesPerColumn;
end;

function GrayColor32(Value: Byte): TColor32;
begin
  Result := $FF000000 or (TColor32(Value) shl 16) or (TColor32(Value) shl 8) or Value;
end;

procedure SaveDebugImage(var Image: TImageData; const FileName: string);
begin
  // Colors without alpha are enough, files are smaller
  ConvertImage(Image, ifR8G8B8);
  EnsureOutputLocation(FileName);
  try
    if not SaveImageToFile(FileName, Image) then
      raise Exception.Create('Could not save debug image: ' + FileName);
  except
    SysUtils.DeleteFile(FileName);
    raise;
  end;
end;

const
  ColorAtPeak = $FF00B000;
  ColorNotAtPeak = $FFE02020;
  ColorBand = $FFD0F0D0;
  ColorSkewAngle = $FF2060FF;
  ColorZero = $FFA0A0A0;
  ColorContent = $FFFF9000;

// Draws the Hough debug image, returns the most votes of a line
function DrawHoughImage(const Details: TSkewDetectionDetails; const Layout: THoughImageLayout;
  var Image: TImageData): Integer;
var
  Cells: TIntegerDynArray;
  AngleIndex, DistanceIndex, Col, Row, Last, K, X, Y, PrevX, PrevY: Integer;
  Base: NativeInt;
  Votes: Integer;
  MaxScore, LogMax: Double;
  Gray: Byte;
  Canvas: TFastARGB32Canvas;
  Pass: Boolean;
  I: Integer;
begin
  Result := 0;
  // Most votes of the accumulator cells shown in one pixel
  SetLength(Cells, Layout.Columns * Layout.Rows);

  Last := Layout.FirstDistance + Layout.Rows * Layout.DistancesPerRow - 1;
  if Last > Details.DistanceCount - 1 then
    Last := Details.DistanceCount - 1;

  for AngleIndex := 0 to Details.AngleCount - 1 do
  begin
    Base := NativeInt(AngleIndex) * Details.DistanceCount;
    Col := AngleIndex div Layout.AnglesPerColumn;

    for DistanceIndex := Layout.FirstDistance to Last do
    begin
      Votes := Details.Accumulator[Base + DistanceIndex];
      if Votes > 0 then
      begin
        Row := (DistanceIndex - Layout.FirstDistance) div Layout.DistancesPerRow;
        if Votes > Cells[Row * Layout.Columns + Col] then
          Cells[Row * Layout.Columns + Col] := Votes;
        if Votes > Result then
          Result := Votes;
      end;
    end;
  end;

  NewImage(Layout.Width, Layout.Height, ifA8R8G8B8, Image);
  Canvas := TFastARGB32Canvas.CreateForData(@Image);
  try
    // White background of the plot, black accumulator
    Canvas.FillColor32 := $FFFFFFFF;
    Canvas.FillRect(Rect(0, 0, Layout.Width, Layout.AccumulatorTop));
    Canvas.FillColor32 := $FF000000;
    Canvas.FillRect(Rect(0, Layout.AccumulatorTop, Layout.Width, Layout.Height));

    // Votes on logarithmic scale, the strongest line is white
    LogMax := Ln(1.0 + Result);

    for Row := 0 to Layout.Rows - 1 do
      for Col := 0 to Layout.Columns - 1 do
      begin
        Votes := Cells[Row * Layout.Columns + Col];
        if Votes > 0 then
        begin
          Gray := ClampToByte(Round(Ln(1.0 + Votes) / LogMax * 255));
          for K := 0 to Layout.ColumnsPerAngle - 1 do
            Canvas.Pixels32[Col * Layout.ColumnsPerAngle + K, Layout.AccumulatorTop + Row] :=
              GrayColor32(Gray);
        end;
      end;

    // Score plot: tolerance band, zero, peak and the result, then the scores
    Canvas.FillMode := fmSolid;
    Canvas.FillColor32 := ColorBand;
    Canvas.FillRect(Rect(
      Round(HoughImageAngleToX(Details, Layout, Details.PeakAngle - Details.Tolerance)), 0,
      Round(HoughImageAngleToX(Details, Layout, Details.PeakAngle + Details.Tolerance)) + 1,
      Layout.PlotHeight));
    Canvas.PenWidth := 1;

    if (Details.AngleStart <= 0) and (Details.AngleStart + (Details.AngleCount - 1) * Details.AngleStep >= 0) then
    begin
      Canvas.PenColor32 := ColorZero;
      X := Round(HoughImageAngleToX(Details, Layout, 0));
      Canvas.VertLine(X, 0, Layout.PlotHeight - 1);
    end;

    Canvas.PenColor32 := ColorAtPeak;
    Canvas.VertLine(Round(HoughImageAngleToX(Details, Layout, Details.PeakAngle)), 0, Layout.PlotHeight - 1);
    Canvas.PenColor32 := ColorSkewAngle;
    Canvas.VertLine(Round(HoughImageAngleToX(Details, Layout, Details.SkewAngle)), 0, Layout.PlotHeight - 1);

    MaxScore := 0;
    for AngleIndex := 0 to Details.AngleCount - 1 do
      if Details.AngleScores[AngleIndex] > MaxScore then
        MaxScore := Details.AngleScores[AngleIndex];

    if MaxScore > 0 then
    begin
      Canvas.PenColor32 := $FF000000;
      PrevX := 0;
      PrevY := 0;

      for AngleIndex := 0 to Details.AngleCount - 1 do
      begin
        X := Round(HoughImageAngleToX(Details, Layout, Details.AngleStart + AngleIndex * Details.AngleStep));
        Y := Layout.PlotHeight - 3 - Round(Details.AngleScores[AngleIndex] / MaxScore * (Layout.PlotHeight - 10));
        if AngleIndex > 0 then
          Canvas.Line(PrevX, PrevY, X, Y)
        else
          Canvas.Line(X, Y, X, Y);
        PrevX := X;
        PrevY := Y;
      end;
    end;

    // Strongest lines circled in the accumulator, the ones used for the result on top
    Canvas.FillMode := fmClear;
    Canvas.PenWidth := 2;
    Canvas.ClipRect := Rect(0, Layout.AccumulatorTop, Layout.Width, Layout.Height);

    for Pass := False to True do
      for I := 0 to High(Details.BestLines) do
        if Details.BestLines[I].AtPeak = Pass then
        begin
          X := Round(HoughImageAngleToX(Details, Layout, Details.BestLines[I].Angle));
          Y := Layout.AccumulatorTop + (Round(Details.BestLines[I].Distance - Details.MinDistance) -
            Layout.FirstDistance) div Layout.DistancesPerRow;
          Canvas.PenColor32 := IffUnsigned(Pass, ColorAtPeak, ColorNotAtPeak);
          Canvas.Ellipse(Rect(X - 6, Y - 6, X + 7, Y + 7));
        end;
  finally
    Canvas.Free;
  end;
end;

procedure GetSkewLineEnds(const Details: TSkewDetectionDetails; const Line: TSkewLine;
  out X1, Y1, X2, Y2: Double);
var
  SinAlpha, CosAlpha, Scale: Extended;
  Distance, AreaWidth, AreaHeight: Double;
begin
  // Same sine and cosine as in the voting (CalcSinCosTables in RotationDetector)
  SinCos(Line.Angle * PI / 180, SinAlpha, CosAlpha);
  if Details.AxisDistance then
  begin
    if Abs(SinAlpha) > Abs(CosAlpha) then
      Scale := 1.0 / Abs(SinAlpha)
    else
      Scale := 1.0 / Abs(CosAlpha);
    SinAlpha := SinAlpha * Scale;
    CosAlpha := CosAlpha * Scale;
  end;

  // Middle of the distance range of the line, Distance = Y * Cos - X * Sin
  Distance := Line.Distance + 0.5;
  AreaWidth := Details.DetectionRect.Right - Details.DetectionRect.Left;
  AreaHeight := Details.DetectionRect.Bottom - Details.DetectionRect.Top;
  if Abs(CosAlpha) >= Abs(SinAlpha) then
  begin
    X1 := 0;
    X2 := AreaWidth;
    Y1 := (Distance + X1 * SinAlpha) / CosAlpha;
    Y2 := (Distance + X2 * SinAlpha) / CosAlpha;
  end
  else
  begin
    Y1 := 0;
    Y2 := AreaHeight;
    X1 := (Y1 * CosAlpha - Distance) / SinAlpha;
    X2 := (Y2 * CosAlpha - Distance) / SinAlpha;
  end;

  X1 := X1 + Details.DetectionRect.Left;
  X2 := X2 + Details.DetectionRect.Left;
  Y1 := Y1 + Details.DetectionRect.Top;
  Y2 := Y2 + Details.DetectionRect.Top;
end;

// Draws the lines debug image, returns how much smaller it is than WorkImage
function DrawLinesImage(const Details: TSkewDetectionDetails; WorkImage: TSingleImage;
  HasContent: Boolean; const ContentRect: TRect; var Image: TImageData): Integer;
var
  Scale, OutWidth, OutHeight, X, Y, SX, SY, Thickness, I: Integer;
  Value, BlockMin: Byte;
  Canvas: TFastARGB32Canvas;
  X1, Y1, X2, Y2: Double;
  Pass: Boolean;

  function ScaleRect(const Area: TRect): TRect;
  begin
    Result := Rect(Area.Left div Scale, Area.Top div Scale, CeilDiv(Area.Right, Scale),
      CeilDiv(Area.Bottom, Scale));
  end;

begin
  Assert(WorkImage.Format = ifGray8);
  Scale := Max(1, CeilDiv(Max(WorkImage.Width, WorkImage.Height), LinesImageMaxSide));
  Result := Scale;
  OutWidth := CeilDiv(WorkImage.Width, Scale);
  OutHeight := CeilDiv(WorkImage.Height, Scale);
  NewImage(OutWidth, OutHeight, ifA8R8G8B8, Image);
  Canvas := TFastARGB32Canvas.CreateForData(@Image);

  try
    // Darkest pixel of each block (text stays visible when downscaled), lightened
    // so that the lines stand out
    for Y := 0 to OutHeight - 1 do
      for X := 0 to OutWidth - 1 do
      begin
        BlockMin := 255;
        for SY := Y * Scale to Min(WorkImage.Height, (Y + 1) * Scale) - 1 do
          for SX := X * Scale to Min(WorkImage.Width, (X + 1) * Scale) - 1 do
          begin
            Value := PByte(GetPixelPointer(WorkImage.ImageDataPointer^, SX, SY, 1))^;
            if Value < BlockMin then
              BlockMin := Value;
          end;
        Canvas.Pixels32[X, Y] := GrayColor32(96 + BlockMin * 159 div 255);
      end;

    Thickness := Max(1, Min(3, Max(OutWidth, OutHeight) div 1000));
    Canvas.PenWidth := Thickness;
    Canvas.FillMode := fmClear;

    // Lines end at the edges of the detection area
    Canvas.ClipRect := ScaleRect(Details.DetectionRect);

    for Pass := False to True do
      for I := 0 to High(Details.BestLines) do
        if Details.BestLines[I].AtPeak = Pass then
        begin
          GetSkewLineEnds(Details, Details.BestLines[I], X1, Y1, X2, Y2);
          Canvas.PenColor32 := IffUnsigned(Pass, ColorAtPeak, ColorNotAtPeak);
          Canvas.Line(Round(X1 / Scale), Round(Y1 / Scale), Round(X2 / Scale), Round(Y2 / Scale));
        end;

    // Frames like in the work image: inside the detection area and around the
    // content, so they do not cover each other when the two are the same
    DrawRectFrame(Image, ScaleRect(Details.DetectionRect), Thickness, ColorSkewAngle, False);
    if HasContent then
      DrawRectFrame(Image, ScaleRect(ContentRect), Thickness, ColorContent, True);
  finally
    Canvas.Free;
  end;
end;

procedure SaveDebugOutput(const Details: TSkewDetectionDetails; WorkImage: TSingleImage;
  HasContent: Boolean; const ContentRect: TRect; const HoughFile, LinesFile, JsonFile: string;
  var Files: TFileNameArray);
var
  Layout: THoughImageLayout;
  Image: TImageData;
  MaxVotes, LinesScale, I: Integer;
  Json: TJsonWriter;
  Text: string;

  procedure AddFile(const FileName: string);
  begin
    SetLength(Files, Length(Files) + 1);
    Files[High(Files)] := ExpandFileName(FileName);
  end;

begin
  WriteLn(Log^, 'Saving debug output (', HoughFile, ', ', LinesFile, ', ', JsonFile, ') ...');

  InitImage(Image);
  try
    Layout := CalcHoughImageLayout(Details);
    MaxVotes := DrawHoughImage(Details, Layout, Image);
    SaveDebugImage(Image, HoughFile);
    AddFile(HoughFile);
    FreeImage(Image);

    LinesScale := DrawLinesImage(Details, WorkImage, HasContent, ContentRect, Image);
    SaveDebugImage(Image, LinesFile);
    AddFile(LinesFile);
  finally
    FreeImage(Image);
  end;

  Json := TJsonWriter.Create;
  try
    Json.BeginObject;
    Json.AddFloat('skewAngle', Details.SkewAngle);
    Json.AddFloat('peakAngle', Details.PeakAngle);
    Json.AddFloat('tolerance', Details.Tolerance);
    Json.AddRect('detectionRect', Details.DetectionRect);
    Json.AddFloat('angleStart', Details.AngleStart);
    Json.AddFloat('angleStep', Details.AngleStep);
    Json.AddInt('angleCount', Details.AngleCount);
    Json.AddFloat('minDistance', Details.MinDistance);
    Json.AddInt('distanceCount', Details.DistanceCount);
    Json.AddBool('axisDistance', Details.AxisDistance);

    Json.BeginObject('houghImage');
    Json.AddString('file', ExpandFileName(HoughFile));
    Json.AddInt('width', Layout.Width);
    Json.AddInt('height', Layout.Height);
    Json.AddInt('plotHeight', Layout.PlotHeight);
    Json.AddInt('accumulatorTop', Layout.AccumulatorTop);
    Json.AddInt('anglesPerColumn', Layout.AnglesPerColumn);
    Json.AddInt('columnsPerAngle', Layout.ColumnsPerAngle);
    Json.AddInt('firstDistance', Layout.FirstDistance);
    Json.AddInt('distancesPerRow', Layout.DistancesPerRow);
    Json.AddInt('maxVotes', MaxVotes);
    Json.EndObject;

    Json.BeginObject('linesImage');
    Json.AddString('file', ExpandFileName(LinesFile));
    Json.AddInt('scale', LinesScale);
    Json.EndObject;

    Json.BeginArray('bestLines');
    for I := 0 to High(Details.BestLines) do
    begin
      Json.BeginObject;
      Json.AddFloat('angle', Details.BestLines[I].Angle);
      Json.AddFloat('distance', Details.BestLines[I].Distance);
      Json.AddInt('votes', Details.BestLines[I].Votes);
      Json.AddBool('atPeak', Details.BestLines[I].AtPeak);
      Json.EndObject;
    end;
    Json.EndArray;

    Json.BeginArray('angleScores');
    for I := 0 to Details.AngleCount - 1 do
      Json.AddFloat('', Details.AngleScores[I], 0);
    Json.EndArray;

    Json.EndObject;
    Text := Json.GetText;
  finally
    Json.Free;
  end;

  try
    WriteTextFile(JsonFile, Text + sLineBreak);
  except
    SysUtils.DeleteFile(JsonFile);
    raise;
  end;
  AddFile(JsonFile);
end;

function BuildJsonReport(const Report: TDeskewReport; Options: TCmdLineOptions;
  const AppVersion: string): string;
var
  Json: TJsonWriter;
  Step: TTimedStep;
  Libraries: TImagingLibraryInfos;
  I: Integer;
begin
  Json := TJsonWriter.Create;
  try
    Json.BeginObject;

    Json.BeginObject('deskew');
    Json.AddString('version', AppVersion);
    Json.AddString('target', SBuildTarget + ', ' + SBuildCompiler);
    Libraries := GetImagingLibraries;
    Json.BeginObject('libraries');
    for I := 0 to High(Libraries) do
    begin
      Json.BeginObject(LowerCase(Libraries[I].Name));
      Json.AddString('backend', Libraries[I].Backend);
      if Libraries[I].Version <> '' then
        Json.AddString('version', Libraries[I].Version)
      else
        Json.AddNull('version');
      Json.EndObject;
    end;
    Json.EndObject;
    Json.EndObject;

    // There is nothing more to tell when Deskew did not even get proper parameters
    if Report.ParamsValid then
    begin
      Json.BeginObject('input');
      Json.AddString('file', ExpandFileName(Options.InputFileName));
      if Report.InputLoaded then
      begin
        Json.AddInt('width', Report.InputWidth);
        Json.AddInt('height', Report.InputHeight);
        Json.AddString('format', Report.InputFormat);
      end
      else
      begin
        Json.AddNull('width');
        Json.AddNull('height');
        Json.AddNull('format');
      end;
      if (Report.DpiX > 0) and (Report.DpiY > 0) then
      begin
        Json.AddFloat('dpiX', Report.DpiX, 3);
        Json.AddFloat('dpiY', Report.DpiY, 3);
      end
      else
      begin
        Json.AddNull('dpiX');
        Json.AddNull('dpiY');
      end;
      Json.EndObject;

      Json.BeginObject('parameters');
      Options.WriteToJson(Json);
      Json.EndObject;

      // Detection part is there only when Deskew got that far
      if Report.DetectionDone then
      begin
        Json.BeginObject('detection');
        Json.AddFloat('skewAngle', Report.SkewAngle);
        Json.AddFloat('confidence', Report.Stats.Confidence, 3);
        Json.AddString('outcome', SJsonDetectionOutcomes[Report.Stats.Outcome]);
        Json.AddBool('reliable', Report.Stats.Outcome = sdoDetected);
        Json.AddInt('threshold', Report.Threshold);
        if Report.HasContent then
          Json.AddRect('contentRect', Report.ContentRect)
        else
          Json.AddNull('contentRect');
        Json.AddRect('detectionRect', Report.DetectionRect);
        Json.AddFloat('peakAngle', Report.Stats.PeakAngle);
        Json.AddFloat('sharpness', Report.Stats.Sharpness, 3);
        Json.AddInt('linesAtPeak', Report.Stats.LinesAtPeak);
        Json.AddInt('bestCount', Report.Stats.BestCount);
        Json.AddInt('pixelCount', Report.Stats.PixelCount);
        Json.AddInt('testedPixels', Report.Stats.TestedPixels);
        Json.AddInt('accumulatorSize', Report.Stats.AccumulatorSize);
        Json.AddInt('accumulatedCounts', Report.Stats.AccumulatedCounts);
        Json.EndObject;
      end;

      Json.AddBool('rotated', Report.Rotated);

      Json.BeginObject('output');
      if ofDetectOnly in Options.OperationalFlags then
        Json.AddNull('file')
      else
        Json.AddString('file', ExpandFileName(Options.OutputFileName));
      Json.AddString('written', SJsonOutputWritten[Report.OutputWritten]);
      if Report.OutputWritten <> owNone then
      begin
        Json.AddInt('width', Report.OutputWidth);
        Json.AddInt('height', Report.OutputHeight);
        Json.AddString('format', Report.OutputFormat);
      end
      else
      begin
        Json.AddNull('width');
        Json.AddNull('height');
        Json.AddNull('format');
      end;

      if (Report.OutputWritten = owSaved) and (Report.TiffCompression >= 0) then
        Json.AddString('tiffCompression', TiffCompressionNames[Report.TiffCompression])
      else
        Json.AddNull('tiffCompression');
      Json.EndObject;

      if Report.WorkImageFile <> '' then
        Json.AddString('workImageFile', Report.WorkImageFile)
      else
        Json.AddNull('workImageFile');

      Json.BeginArray('debugFiles');
      for I := 0 to High(Report.DebugFiles) do
        Json.AddString('', Report.DebugFiles[I]);
      Json.EndArray;

      Json.BeginObject('timingsMs');
      for Step := Low(TTimedStep) to High(TTimedStep) do
        if Report.Timings[Step] >= 0 then
          Json.AddFloat(SJsonTimedSteps[Step], Report.Timings[Step] / 1000, 3)
        else
          Json.AddNull(SJsonTimedSteps[Step]);
      Json.AddFloat('total', (GetTimeMicroseconds - Report.StartTime) / 1000, 3);
      Json.EndObject;
    end;

    if Report.ErrorMessage <> '' then
      Json.AddString('error', Report.ErrorMessage)
    else
      Json.AddNull('error');

    Json.EndObject;
    Result := Json.GetText;
  finally
    Json.Free;
  end;
end;

procedure WriteReports(var Report: TDeskewReport; Options: TCmdLineOptions;
  const AppVersion: string);
var
  FileName, ReportText: string;
begin
  if Options.HelpRequested or not (Options.JsonToStdOut or Options.JsonReportFile) then
    Exit;

  ReportText := BuildJsonReport(Report, Options, AppVersion);

  // File name is not known when there is something wrong with the parameters
  FileName := Options.JsonReportFileName;
  if Options.JsonReportFile and (FileName <> '') then
  try
    WriteTextFile(FileName, ReportText + sLineBreak);
  except
    on E: Exception do
    begin
      WriteLn(Log^);
      WriteLn(Log^, 'Could not write report file ', FileName, ': ', E.Message);
      ExitCode := 1;
      // The other report should know
      if Report.ErrorMessage = '' then
      begin
        Report.ErrorMessage := 'Could not write report file: ' + E.Message;
        ReportText := BuildJsonReport(Report, Options, AppVersion);
      end;
    end;
  end;

  if Options.JsonToStdOut then
  begin
    WriteLn(Output, ReportText);
    Flush(Output);
  end;
end;

initialization
  Log := @Output;
end.
