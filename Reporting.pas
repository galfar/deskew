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
    tsWorkImage, tsFormatConversion, tsRotation, tsSave);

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
    // In microseconds, negative for steps that did not run. Steps that run
    // more than once (thresholding with -r auto, format conversions) are summed.
    Timings: array[TTimedStep] of Int64;
    ErrorMessage: string;
  end;

  PTextFile = ^Text;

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
    'Skew detection', 'Save work image', 'Convert pixel format', 'Rotate image', 'Save output file');

  // Names used in JSON report
  SJsonTimedSteps: array[TTimedStep] of string = (
    'load', 'grayConversion', 'thresholding', 'contentDetection', 'skewDetection',
    'workImage', 'formatConversion', 'rotation', 'save');
  SJsonDetectionOutcomes: array[TSkewDetectionOutcome] of string = (
    'detected', 'noContent', 'lowConfidence', 'atRangeLimit');
  SJsonOutputWritten: array[TOutputWritten] of string = ('none', 'saved', 'copied');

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
  ImagingTypes,
  Imaging,
  ImagingUtility,
  Utils,
  ImageUtils;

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
  FileData: AnsiString;
  Stream: TFileStream;
begin
  if Options.HelpRequested or not (Options.JsonToStdOut or Options.JsonReportFile) then
    Exit;

  ReportText := BuildJsonReport(Report, Options, AppVersion);

  // File name is not known when there is something wrong with the parameters
  FileName := Options.JsonReportFileName;
  if Options.JsonReportFile and (FileName <> '') then
  try
    FileData := AnsiString(ReportText + sLineBreak);
    EnsureOutputLocation(FileName);
    Stream := TFileStream.Create(FileName, fmCreate);
    try
      Stream.WriteBuffer(FileData[1], Length(FileData));
    finally
      Stream.Free;
    end;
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
