unit TestReporting;

interface

uses
  Types, Classes, SysUtils,
  DeskewTestUtils,
  ImagingTiff,
  CmdLineOptions, RotationDetector, Reporting;

type
  TTestReporting = class(TDeskewTestCase)
  private
    FOptions: TCmdLineOptions;
    FReport: TDeskewReport;
    function Build: string;
    procedure AssertHas(const Msg, Expected, Text: string);
    procedure AssertHasNot(const Msg, NotExpected, Text: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestInitReport;
    procedure TestInvalidParams;
    procedure TestBeforeDetection;
    procedure TestDetection;
    procedure TestOutput;
    procedure TestOutcomeNames;
    procedure TestFormatNiceNumber;
    procedure TestSupportedFileFormats;
    procedure TestDebugFiles;
    procedure TestHoughImageLayout;
    procedure TestHoughImageAngleToX;
  end;

implementation

{ TTestReporting }

procedure TTestReporting.SetUp;
begin
  FOptions := TCmdLineOptions.Create;
  InitReport(FReport);
end;

procedure TTestReporting.TearDown;
begin
  FOptions.Free;
end;

function TTestReporting.Build: string;
begin
  Result := BuildJsonReport(FReport, FOptions, '9.99');
end;

procedure TTestReporting.AssertHas(const Msg, Expected, Text: string);
begin
  AssertTrue(Msg + ': ' + Expected, Pos(Expected, Text) > 0);
end;

procedure TTestReporting.AssertHasNot(const Msg, NotExpected, Text: string);
begin
  AssertTrue(Msg + ': ' + NotExpected, Pos(NotExpected, Text) = 0);
end;

procedure TTestReporting.TestInitReport;
var
  Step: TTimedStep;
begin
  AssertFalse('params', FReport.ParamsValid);
  AssertFalse('loaded', FReport.InputLoaded);
  AssertFalse('detection', FReport.DetectionDone);
  AssertFalse('rotated', FReport.Rotated);
  AssertTrue('written', FReport.OutputWritten = owNone);
  AssertTrue('tiff compression', FReport.TiffCompression = -1);
  AssertEquals('work image', '', FReport.WorkImageFile);
  AssertEquals('error', '', FReport.ErrorMessage);
  for Step := Low(TTimedStep) to High(TTimedStep) do
    AssertTrue('timing ' + SJsonTimedSteps[Step], FReport.Timings[Step] < 0);
end;

procedure TTestReporting.TestInvalidParams;
var
  Json: string;
begin
  FReport.ErrorMessage := 'Invalid parameters!';
  Json := Build;
  AssertHas('version', '"version": "9.99"', Json);
  AssertHas('libraries', '"libraries": {', Json);
  AssertHas('error', '"error": "Invalid parameters!"', Json);
  // Nothing else is known without valid parameters
  AssertHasNot('input', '"input"', Json);
  AssertHasNot('parameters', '"parameters"', Json);
  AssertHasNot('output', '"output"', Json);
  AssertHasNot('timings', '"timingsMs"', Json);
end;

procedure TTestReporting.TestBeforeDetection;
var
  Json: string;
begin
  AssertTrue('parse', FOptions.Parse(['in.png']));
  FReport.ParamsValid := True;
  Json := Build;
  AssertHas('input', '"input": {', Json);
  AssertHas('width', '"width": null', Json);
  AssertHas('dpi', '"dpiX": null', Json);
  AssertHas('parameters', '"parameters": {', Json);
  AssertHasNot('detection', '"detection"', Json);
  AssertHas('rotated', '"rotated": false', Json);
  AssertHas('written', '"written": "none"', Json);
  AssertHas('work image', '"workImageFile": null', Json);
  AssertHas('timing not run', '"load": null', Json);
  AssertHas('total', '"total": ', Json);
  AssertHas('no error', '"error": null', Json);
end;

procedure TTestReporting.TestDetection;
var
  Json: string;
begin
  AssertTrue('parse', FOptions.Parse(['in.png']));
  FReport.ParamsValid := True;
  FReport.InputLoaded := True;
  FReport.InputWidth := 640;
  FReport.InputHeight := 480;
  FReport.InputFormat := 'X8R8G8B8';
  FReport.DpiX := 300;
  FReport.DpiY := 300;
  FReport.DetectionDone := True;
  FReport.Threshold := 128;
  FReport.HasContent := True;
  FReport.ContentRect := Rect(10, 20, 600, 450);
  FReport.DetectionRect := Rect(0, 0, 640, 480);
  FReport.SkewAngle := 1.25;
  FillChar(FReport.Stats, SizeOf(FReport.Stats), 0);
  FReport.Stats.Outcome := sdoDetected;
  FReport.Stats.Confidence := 0.75;
  FReport.Stats.LinesAtPeak := 20;
  FReport.Timings[tsLoad] := 1500;
  Json := Build;
  AssertHas('width', '"width": 640', Json);
  AssertHas('format', '"format": "X8R8G8B8"', Json);
  AssertHas('dpi', '"dpiX": 300', Json);
  AssertHas('angle', '"skewAngle": 1.25', Json);
  AssertHas('confidence', '"confidence": 0.75', Json);
  AssertHas('outcome', '"outcome": "detected"', Json);
  AssertHas('reliable', '"reliable": true', Json);
  AssertHas('threshold', '"threshold": 128', Json);
  AssertHas('content', '"contentRect": [10, 20, 600, 450]', Json);
  AssertHas('detection rect', '"detectionRect": [0, 0, 640, 480]', Json);
  AssertHas('lines', '"linesAtPeak": 20', Json);
  AssertHas('timing', '"load": 1.5', Json);

  FReport.HasContent := False;
  FReport.Stats.Outcome := sdoNoContent;
  Json := Build;
  AssertHas('no content rect', '"contentRect": null', Json);
  AssertHas('outcome', '"outcome": "noContent"', Json);
  AssertHas('not reliable', '"reliable": false', Json);
end;

procedure TTestReporting.TestOutput;
var
  Json: string;
begin
  AssertTrue('parse', FOptions.Parse(['-o', 'out.tif', 'in.png']));
  FReport.ParamsValid := True;
  FReport.OutputWritten := owSaved;
  FReport.OutputWidth := 700;
  FReport.OutputHeight := 500;
  FReport.OutputFormat := 'R8G8B8';
  FReport.TiffCompression := TiffCompressionOptionLzw;
  FReport.WorkImageFile := 'out.work.png';
  Json := Build;
  AssertHas('written', '"written": "saved"', Json);
  AssertHas('width', '"width": 700', Json);
  AssertHas('tiff', '"tiffCompression": "lzw"', Json);
  AssertHas('work image', '"workImageFile": "out.work.png"', Json);

  // Copied file is not written by the TIFF writer
  FReport.OutputWritten := owCopied;
  Json := Build;
  AssertHas('written', '"written": "copied"', Json);
  AssertHasNot('tiff', '"tiffCompression": "lzw"', Json);

  // Detect only: no output file
  AssertTrue('parse', FOptions.Parse(['-g', 'd', 'in.png']));
  FReport.OutputWritten := owNone;
  Json := Build;
  AssertHas('file', '"file": null', Json);
  AssertHas('width', '"width": null', Json);
end;

procedure TTestReporting.TestOutcomeNames;
var
  Outcome: TSkewDetectionOutcome;
begin
  // Names in JSON report are read by scripts and the WebUI
  AssertEquals('detected', 'detected', SJsonDetectionOutcomes[sdoDetected]);
  AssertEquals('no content', 'noContent', SJsonDetectionOutcomes[sdoNoContent]);
  AssertEquals('low confidence', 'lowConfidence', SJsonDetectionOutcomes[sdoLowConfidence]);
  AssertEquals('range limit', 'atRangeLimit', SJsonDetectionOutcomes[sdoAtRangeLimit]);
  // Every unreliable outcome has a reason for the user
  for Outcome := Low(TSkewDetectionOutcome) to High(TSkewDetectionOutcome) do
    AssertTrue('reason ' + SJsonDetectionOutcomes[Outcome],
      (Outcome = sdoDetected) = (SDetectionOutcomeReasons[Outcome] = ''));
end;

procedure TTestReporting.TestFormatNiceNumber;
begin
  AssertEquals('no width', '1,234,567', FormatNiceNumber(1234567, 0));
  AssertEquals('width', '      12,345', FormatNiceNumber(12345, 12));
  AssertEquals('zero', '0', FormatNiceNumber(0, 0));
end;

procedure TTestReporting.TestSupportedFileFormats;
var
  InFormats, OutFormats: string;

  function Has(const List, Name: string): Boolean;
  begin
    Result := Pos(', ' + Name + ', ', ', ' + List + ', ') > 0;
  end;

begin
  // All the formats are linked in through MainUnit
  GetSupportedFileFormats(InFormats, OutFormats);
  AssertTrue('input PNG', Has(InFormats, 'PNG'));
  AssertTrue('input JPEG', Has(InFormats, 'JPEG'));
  AssertTrue('input TIFF', Has(InFormats, 'TIFF'));
  AssertTrue('input WEBP', Has(InFormats, 'WEBP'));
  AssertTrue('output PNG', Has(OutFormats, 'PNG'));
  AssertTrue('output JPEG', Has(OutFormats, 'JPEG'));
  AssertTrue('output TIFF', Has(OutFormats, 'TIFF'));
  // Common names, not extensions, and not the formats left out
  AssertFalse('JPG', Has(InFormats, 'JPG'));
  AssertFalse('TIF', Has(InFormats, 'TIF'));
  AssertFalse('PAM', Has(InFormats, 'PAM') or Has(OutFormats, 'PAM'));
  AssertFalse('PFM', Has(InFormats, 'PFM') or Has(OutFormats, 'PFM'));
  AssertEquals('upper case', UpperCase(InFormats), InFormats);
end;

procedure TTestReporting.TestDebugFiles;
var
  Json: string;
begin
  AssertTrue('parse', FOptions.Parse(['in.png']));
  FReport.ParamsValid := True;
  Json := Build;
  AssertHas('none', '"debugFiles": []', Json);
  AssertHas('timing', '"debugOutput": null', Json);

  SetLength(FReport.DebugFiles, 2);
  FReport.DebugFiles[0] := 'in.hough.png';
  FReport.DebugFiles[1] := 'in.lines.png';
  FReport.Timings[tsDebugOutput] := 2000;
  Json := Build;
  AssertHas('files', '"debugFiles": [' + sLineBreak + '    "in.hough.png",' + sLineBreak +
    '    "in.lines.png"' + sLineBreak + '  ]', Json);
  AssertHas('timing', '"debugOutput": 2', Json);
end;

procedure TTestReporting.TestHoughImageLayout;
var
  Details: TSkewDetectionDetails;
  Layout: THoughImageLayout;
  AngleIndex: Integer;
begin
  Details := Default(TSkewDetectionDetails);
  Details.AngleStart := -10;
  Details.AngleStep := 0.1;
  Details.AngleCount := 201;
  Details.DistanceCount := 10000;
  SetLength(Details.Accumulator, Details.AngleCount * Details.DistanceCount);

  // No votes at all
  Layout := CalcHoughImageLayout(Details);
  AssertTrue('empty: rows', Layout.Rows = 1);
  AssertTrue('empty: first', Layout.FirstDistance = 0);

  // Votes only in distances 3000..7999 (in different angles): rows without votes are
  // left out, the rest shrunk to at most HoughMaxRows rows
  Details.Accumulator[5 * Details.DistanceCount + 3000] := 1;
  Details.Accumulator[150 * Details.DistanceCount + 7999] := 2;
  Details.Accumulator[100 * Details.DistanceCount + 5000] := 7;
  Layout := CalcHoughImageLayout(Details);
  AssertTrue('first distance', Layout.FirstDistance = 3000);
  AssertTrue('distances per row', Layout.DistancesPerRow = 3);
  AssertTrue('rows', Layout.Rows = 1667);
  AssertTrue('rows fit', Layout.Rows <= HoughMaxRows);
  // Few angles are widened
  AssertTrue('angles per column', Layout.AnglesPerColumn = 1);
  AssertTrue('columns per angle', Layout.ColumnsPerAngle = 4);
  AssertTrue('columns', Layout.Columns = 804);
  AssertTrue('width', Layout.Width = 804);
  AssertTrue('height', Layout.Height = Layout.AccumulatorTop + Layout.Rows);
  AssertTrue('plot above', Layout.AccumulatorTop >= Layout.PlotHeight);

  // Many angles share columns
  Details.AngleCount := 18001;
  Details.AngleStep := 0.01;
  Details.DistanceCount := 10;
  SetLength(Details.Accumulator, 0);
  SetLength(Details.Accumulator, Details.AngleCount * Details.DistanceCount);
  for AngleIndex := 0 to Details.AngleCount - 1 do
    Details.Accumulator[AngleIndex * Details.DistanceCount + 4] := 1;
  Layout := CalcHoughImageLayout(Details);
  AssertTrue('many: angles per column', Layout.AnglesPerColumn = 5);
  AssertTrue('many: columns per angle', Layout.ColumnsPerAngle = 1);
  AssertTrue('many: columns', Layout.Columns = 3601);
  AssertTrue('many: width fits', Layout.Width <= HoughMaxWidth);
  AssertTrue('many: one row', (Layout.Rows = 1) and (Layout.FirstDistance = 4));
end;

procedure TTestReporting.TestHoughImageAngleToX;
var
  Details: TSkewDetectionDetails;
  Layout: THoughImageLayout;
begin
  Details := Default(TSkewDetectionDetails);
  Details.AngleStart := -10;
  Details.AngleStep := 0.1;
  Details.AngleCount := 201;
  Layout := Default(THoughImageLayout);
  Layout.AnglesPerColumn := 1;
  Layout.ColumnsPerAngle := 4;
  // Middle of the columns of the angle
  AssertTrue('first', Abs(HoughImageAngleToX(Details, Layout, -10) - 2.0) < 1E-9);
  AssertTrue('zero', Abs(HoughImageAngleToX(Details, Layout, 0) - 402.0) < 1E-9);
  AssertTrue('last', Abs(HoughImageAngleToX(Details, Layout, 10) - 802.0) < 1E-9);
  Layout.AnglesPerColumn := 5;
  Layout.ColumnsPerAngle := 1;
  AssertTrue('shared column', Abs(HoughImageAngleToX(Details, Layout, -10) - 0.1) < 1E-9);
end;

initialization
  RegisterTest(TTestReporting);
end.
