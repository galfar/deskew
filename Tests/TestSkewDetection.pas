unit TestSkewDetection;

interface

uses
  Types, Classes, SysUtils,
  DeskewTestUtils,
  ImagingTypes, Imaging, ImagingClasses, ImagingUtility,
  Utils,
  ImageUtils,
  RotationDetector,
  Reporting;

type
  { Base for tests working with synthetic page images: white 8bit grayscale
    page with black "text" and other stuff drawn on it. }
  TPageImageTestCase = class(TDeskewTestCase)
  protected const
    PageWidth = 600;
    PageHeight = 800;
    Threshold = 128;
    ColorBlack = 0;
    ColorWhite = 255;
  protected
    FImage: TSingleImage;
    FRandSeed: Cardinal;

    procedure SetUp; override;
    procedure TearDown; override;

    // Deterministic pseudo random numbers in range [0, Range)
    function NextRandom(Range: Integer): Integer;
    // Draws lines of glyph-like blocks with base lines skewed by given angle.
    // Positive angle: lines go down towards the right side of the page.
    procedure DrawTextLines(Angle: Double; const Area: TRect; LineHeight: Integer = 24);
    // Draws thin straight line across the area skewed by given angle
    procedure DrawRule(Angle: Double; const Area: TRect; Y: Integer);
    procedure DrawDots(Count: Integer);
    // Makes everything outside of the page area black (like a scanner bed)
    procedure DrawBedAround(const PageArea: TRect);
  end;

  TTestSkewDetection = class(TPageImageTestCase)
  private
    FStats: TCalcSkewAngleStats;

    function Detect(MaxAngle: Double = 10; AngleStep: Double = 0.1; DetectionArea: PRect = nil): Double;
    procedure AssertAngle(const AMessage: string; Expected, Actual: Double; Tolerance: Double = 0.1);
    procedure AssertOutcome(const AMessage: string; Expected: TSkewDetectionOutcome);
  published
    procedure TestTextAngles;
    procedure TestStats;
    procedure TestBlankPage;
    procedure TestFewPixels;
    procedure TestRandomDots;
    procedure TestSkewFarOutsideRange;
    procedure TestSkewJustOutsideRange;
    procedure TestLongLinesDoNotOutvoteText;
    procedure TestDetectionArea;
    procedure TestTooLargeAccumulator;
    procedure TestTinyImages;
    procedure TestCoarseAngleStep;
    procedure TestFullAngleRange;
    procedure TestNoPreferenceForDiagonal;
    procedure TestColumnsAndTable;
    procedure TestDetails;
    procedure TestDetailsAxisDistance;
  end;

  TTestContentDetection = class(TPageImageTestCase)
  private
    FContentRect: TRect;

    function DetectContent(SearchRect: PRect = nil): Boolean;
    // Checks that the found content rect contains Expected rect and is not
    // larger than it by more than the tolerance on any side.
    procedure AssertContentRect(const AMessage: string; const Expected: TRect; Tolerance: Integer = 16);
  published
    procedure TestBlankPage;
    procedure TestTextBlock;
    procedure TestDustIsIgnored;
    procedure TestEmptyPageOnBed;
    procedure TestTextPageOnBed;
    procedure TestSearchRect;
    procedure TestPictureOverPageEdge;
    procedure TestContentInCorner;
  end;

implementation

uses
  Math;

{ TPageImageTestCase }

procedure TPageImageTestCase.SetUp;
begin
  FImage := TSingleImage.CreateFromParams(PageWidth, PageHeight, ifGray8);
  FImage.Fill(ColorWhite);
  FRandSeed := 12345;
end;

procedure TPageImageTestCase.TearDown;
begin
  FImage.Free;
end;

function TPageImageTestCase.NextRandom(Range: Integer): Integer;
begin
  // Numerical Recipes LCG, upper bits are random enough for drawing
  FRandSeed := Cardinal((Int64(FRandSeed) * 1664525 + 1013904223) and $FFFFFFFF);
  Result := Integer((FRandSeed shr 8) mod Cardinal(Range));
end;

procedure TPageImageTestCase.DrawTextLines(Angle: Double; const Area: TRect; LineHeight: Integer);
var
  X, Y, GlyphWidth, GlyphHeight, BaseLine, CenterX: Integer;
  Slope: Double;
begin
  Slope := Tan(DegToRad(Angle));
  CenterX := (Area.Left + Area.Right) div 2;
  Y := Area.Top + LineHeight;

  while Y <= Area.Bottom do
  begin
    X := Area.Left;
    while X < Area.Right - 10 do
    begin
      GlyphWidth := 5 + NextRandom(6);
      GlyphHeight := 10 + 4 * NextRandom(2);
      BaseLine := Y + Round((X - CenterX) * Slope);
      FImage.FillRect(Rect(X, BaseLine - GlyphHeight, X + GlyphWidth - 2, BaseLine), ColorBlack);
      Inc(X, GlyphWidth);
      if NextRandom(6) = 0 then
        Inc(X, 8); // space between words
    end;
    Inc(Y, LineHeight);
  end;
end;

procedure TPageImageTestCase.DrawRule(Angle: Double; const Area: TRect; Y: Integer);
var
  X, CenterX, LineY: Integer;
  Slope: Double;
begin
  Slope := Tan(DegToRad(Angle));
  CenterX := (Area.Left + Area.Right) div 2;
  for X := Area.Left to Area.Right - 1 do
  begin
    LineY := Y + Round((X - CenterX) * Slope);
    FImage.FillRect(Rect(X, LineY - 2, X + 1, LineY), ColorBlack);
  end;
end;

procedure TPageImageTestCase.DrawDots(Count: Integer);
var
  I, X, Y: Integer;
begin
  for I := 0 to Count - 1 do
  begin
    X := NextRandom(FImage.Width);
    Y := NextRandom(FImage.Height);
    FImage.FillRect(Rect(X, Y, X + 1, Y + 1), ColorBlack);
  end;
end;

procedure TPageImageTestCase.DrawBedAround(const PageArea: TRect);
begin
  FImage.FillRect(Rect(0, 0, FImage.Width, PageArea.Top), ColorBlack);
  FImage.FillRect(Rect(0, PageArea.Bottom, FImage.Width, FImage.Height), ColorBlack);
  FImage.FillRect(Rect(0, 0, PageArea.Left, FImage.Height), ColorBlack);
  FImage.FillRect(Rect(PageArea.Right, 0, FImage.Width, FImage.Height), ColorBlack);
end;

{ TTestSkewDetection }

function TTestSkewDetection.Detect(MaxAngle, AngleStep: Double; DetectionArea: PRect): Double;
begin
  FillChar(FStats, SizeOf(FStats), 0);
  Result := CalcRotationAngle(MaxAngle, AngleStep, Threshold, FImage.Width, FImage.Height,
    FImage.Bits, DetectionArea, @FStats);
end;

procedure TTestSkewDetection.AssertAngle(const AMessage: string; Expected, Actual: Double; Tolerance: Double);
begin
  AssertTrue(Format('%s: expected angle %.3f but was %.3f', [AMessage, Expected, Actual]),
    Abs(Expected - Actual) <= Tolerance);
end;

procedure TTestSkewDetection.AssertOutcome(const AMessage: string; Expected: TSkewDetectionOutcome);
begin
  AssertTrue(Format('%s: expected outcome %d but was %d (confidence %.3f)',
    [AMessage, Ord(Expected), Ord(FStats.Outcome), FStats.Confidence]), Expected = FStats.Outcome);
end;

procedure TTestSkewDetection.TestTextAngles;
const
  Angles: array[0..5] of Double = (0, 0.3, 2, -2, 5.5, -9);
var
  I: Integer;
  Angle: Double;
begin
  for I := Low(Angles) to High(Angles) do
  begin
    FImage.Fill(ColorWhite);
    DrawTextLines(Angles[I], Rect(60, 60, 540, 740));

    Angle := Detect;

    AssertAngle('Text at ' + FloatToStr(Angles[I]), Angles[I], Angle);
    AssertOutcome('Text at ' + FloatToStr(Angles[I]), sdoDetected);
    AssertTrue('Confidence above minimum', FStats.Confidence >= MinDetectionConfidence);
    AssertAngle('Peak angle', Angles[I], FStats.PeakAngle, 0.15);
  end;
end;

procedure TTestSkewDetection.TestStats;
var
  Area: TRect;
begin
  DrawTextLines(1, Rect(60, 60, 540, 740));

  Detect;
  // Last row cannot be tested (needs a row below)
  AssertTrue('Pixel count: page', FStats.PixelCount = Int64(PageWidth) * (PageHeight - 1));
  AssertTrue('Tested pixels', (FStats.TestedPixels > 1000) and (FStats.TestedPixels < FStats.PixelCount));
  // Each tested pixel votes once for each tested angle: -10 to 10 by 0.1 is 201 of them
  AssertTrue('Accumulated counts', FStats.AccumulatedCounts = FStats.TestedPixels * 201);
  AssertTrue('Accumulator size', FStats.AccumulatorSize = 2 * (PageWidth + PageHeight - 1) * 201);
  AssertTrue('Best count', (FStats.BestCount > 100) and (FStats.BestCount <= PageWidth));
  AssertTrue('Lines at peak', FStats.LinesAtPeak = 20);
  AssertTrue('Sharpness', (FStats.Sharpness > 0.5) and (FStats.Sharpness <= 1));
  AssertTrue('Confidence', (FStats.Confidence > 0.9) and (FStats.Confidence <= 1));

  Area := Rect(100, 100, 300, 500);
  Detect(10, 0.1, @Area);
  AssertTrue('Pixel count: area', FStats.PixelCount = 200 * 400);
end;

procedure TTestSkewDetection.TestBlankPage;
var
  Angle: Double;
begin
  // Nothing at all on the page: there used to be -MaxAngle returned
  Angle := Detect;

  AssertEquals('Angle of blank page', 0.0, Angle);
  AssertOutcome('Blank page', sdoNoContent);
  AssertEquals('Confidence', 0.0, FStats.Confidence);
  AssertTrue('No tested pixels', FStats.TestedPixels = 0);
  AssertTrue('No lines', FStats.BestCount = 0);
end;

procedure TTestSkewDetection.TestFewPixels;
begin
  DrawDots(8);
  // Angles of single pixels mean nothing: no content gives angle 0
  AssertEquals('Angle', 0.0, Detect);
  AssertOutcome('Few dots', sdoNoContent);
  AssertEquals('Confidence', 0.0, FStats.Confidence);
end;

procedure TTestSkewDetection.TestRandomDots;
begin
  // Sparse dust
  DrawDots(500);
  Detect;
  AssertOutcome('Dust', sdoLowConfidence);
  AssertTrue('Dust confidence', FStats.Confidence < MinDetectionConfidence);

  // Dense noise
  DrawDots(40000);
  Detect;
  AssertOutcome('Noise', sdoLowConfidence);
  AssertTrue('Noise confidence', FStats.Confidence < MinDetectionConfidence);
end;

procedure TTestSkewDetection.TestSkewFarOutsideRange;
begin
  DrawTextLines(20, Rect(60, 100, 540, 700));
  Detect(5);
  AssertTrue('Outcome is not "detected"', FStats.Outcome <> sdoDetected);

  // Larger max angle finds it
  AssertAngle('Larger range', 20, Detect(25));
  AssertOutcome('Larger range', sdoDetected);
end;

procedure TTestSkewDetection.TestSkewJustOutsideRange;
begin
  DrawTextLines(5.3, Rect(60, 60, 540, 740));
  Detect(5);
  AssertOutcome('Just outside', sdoAtRangeLimit);
  AssertAngle('Peak at the range limit', 5, FStats.PeakAngle, 0.001);

  // Both ends of the range are tested
  FImage.Fill(ColorWhite);
  DrawTextLines(-5.3, Rect(60, 60, 540, 740));
  Detect(5);
  AssertOutcome('Just outside, negative', sdoAtRangeLimit);
  AssertAngle('Peak at the negative range limit', -5, FStats.PeakAngle, 0.001);

  FImage.Fill(ColorWhite);
  DrawTextLines(5.3, Rect(60, 60, 540, 740));

  AssertAngle('Larger range', 5.3, Detect(10));
  AssertOutcome('Larger range', sdoDetected);
end;

procedure TTestSkewDetection.TestLongLinesDoNotOutvoteText;
var
  Angle: Double;
begin
  // Text is skewed by 2 degrees and there are a few long straight lines
  // going in a different direction (like edges of pages in a book scan).
  // These lines are much stronger than any text line.
  DrawTextLines(2, Rect(100, 100, 500, 700));
  DrawRule(-3, Rect(10, 0, 590, 800), 50);
  DrawRule(-3, Rect(10, 0, 590, 800), 60);
  DrawRule(-3, Rect(10, 0, 590, 800), 750);

  Angle := Detect;

  AssertAngle('Angle of text', 2, Angle);
  AssertAngle('Peak angle', 2, FStats.PeakAngle, 0.15);
  AssertOutcome('Text with long lines', sdoDetected);
  AssertTrue('Strongest lines are not the text', FStats.LinesAtPeak < 20);
end;

procedure TTestSkewDetection.TestDetectionArea;
var
  Area: TRect;
begin
  // Upper half of the page is skewed differently than the lower one
  DrawTextLines(-4, Rect(60, 40, 540, 380));
  DrawTextLines(3, Rect(60, 420, 540, 760));

  Area := Rect(40, 20, 560, 390);
  AssertAngle('Upper half', -4, Detect(10, 0.1, @Area));
  AssertOutcome('Upper half', sdoDetected);

  Area := Rect(40, 410, 560, 780);
  AssertAngle('Lower half', 3, Detect(10, 0.1, @Area));
  AssertOutcome('Lower half', sdoDetected);

  // Only the part inside the image is used
  Area := Rect(40, 410, PageWidth + 200, PageHeight + 200);
  AssertAngle('Lower half, area over the image edge', 3, Detect(10, 0.1, @Area));
  AssertOutcome('Lower half, area over the image edge', sdoDetected);

  Area := Rect(PageWidth + 10, 0, PageWidth + 300, 300);
  AssertEquals('Area outside of the image', 0.0, Detect(10, 0.1, @Area));
  AssertOutcome('Area outside of the image', sdoNoContent);
end;

procedure TTestSkewDetection.TestTooLargeAccumulator;
var
  Raised: Boolean;
begin
  Raised := False;
  try
    // 2 * (600 + 799) distances * 1 800 000 angles
    Detect(90, 0.0001);
  except
    on E: Exception do
      Raised := Pos('too large', E.Message) > 0;
  end;
  AssertTrue('Exception raised', Raised);
end;

procedure TTestSkewDetection.TestTinyImages;
const
  Sizes: array[0..5, 0..1] of Integer = ((1, 1), (2, 1), (600, 1), (1, 2), (5, 5), (1, 800));
var
  I: Integer;
  Name: string;
  Angle: Double;
begin
  // One pixel high images have no row to test against, the others too few
  // base line pixels: nothing to detect, no crash
  for I := Low(Sizes) to High(Sizes) do
  begin
    Name := Format('%dx%d', [Sizes[I, 0], Sizes[I, 1]]);
    FImage.RecreateImageData(Sizes[I, 0], Sizes[I, 1], ifGray8);
    FImage.Fill(ColorWhite);
    FImage.FillRect(Rect(0, 0, Sizes[I, 0], 1), ColorBlack);

    Angle := Detect;
    AssertOutcome(Name, sdoNoContent);
    // With a few tested pixels the angle is that of some of their one pixel
    // "lines", it is used only when the rotation is forced (-g f)
    if FStats.TestedPixels = 0 then
      AssertEquals(Name + ': angle', 0.0, Angle)
    else
      AssertTrue(Name + ': angle in range', Abs(Angle) <= 10);
  end;

  // Two rows and a long line is enough
  FImage.RecreateImageData(600, 2, ifGray8);
  FImage.Fill(ColorWhite);
  FImage.FillRect(Rect(0, 0, 600, 1), ColorBlack);
  AssertAngle('600x2 line', 0, Detect);
  AssertOutcome('600x2 line', sdoDetected);
end;

procedure TTestSkewDetection.TestCoarseAngleStep;
const
  Steps: array[0..2] of Double = (0.25, 0.5, 1.0);
var
  I: Integer;
begin
  // Result is within one step of the real angle, outcome is not influenced by the step
  DrawTextLines(2.3, Rect(60, 60, 540, 740));
  for I := Low(Steps) to High(Steps) do
  begin
    AssertAngle('Step ' + FloatToStr(Steps[I]), 2.3, Detect(10, Steps[I]), Steps[I]);
    AssertOutcome('Step ' + FloatToStr(Steps[I]), sdoDetected);
  end;
end;

procedure TTestSkewDetection.TestNoPreferenceForDiagonal;
const
  MaxAngle = 46;
begin
  // Pixel grid lines up with the tested lines at exactly +-45 degrees: noise with
  // no direction at all must not get its peak there
  DrawDots(40000);
  Detect(MaxAngle);
  AssertTrue(Format('Noise peak at %.1f', [FStats.PeakAngle]), Abs(Abs(FStats.PeakAngle) - 45) > 0.05);

  // Distance along the dominant axis must still find text skewed a lot
  FImage.Fill(ColorWhite);
  DrawTextLines(-33, Rect(60, 60, 540, 740));
  AssertAngle('Text at -33', -33, Detect(MaxAngle));
  AssertOutcome('Text at -33', sdoDetected);
end;

procedure TTestSkewDetection.TestFullAngleRange;
begin
  // -a 90 is the largest max angle the CLI accepts
  DrawTextLines(-3, Rect(60, 60, 540, 740));
  AssertAngle('Max angle 90', -3, Detect(90, 0.5), 0.5);
  AssertOutcome('Max angle 90', sdoDetected);
end;

procedure TTestSkewDetection.TestColumnsAndTable;
const
  Angle = 1.5;
var
  Slope: Double;
  I, Y, X, Shift: Integer;
begin
  // Two columns with different line spacing and a table with horizontal and
  // vertical rules below them, everything skewed by the same angle
  DrawTextLines(Angle, Rect(40, 60, 290, 500), 24);
  DrawTextLines(Angle, Rect(310, 60, 560, 500), 31);

  for I := 0 to 3 do
    DrawRule(Angle, Rect(40, 0, 560, 800), 540 + I * 60);

  // Vertical rules lean by the same angle (rotation of the page)
  Slope := Tan(DegToRad(Angle));
  for I := 0 to 3 do
    for Y := 520 to 720 do
    begin
      X := 40 + I * 173;
      Shift := Round(-(Y - 400) * Slope);
      FImage.FillRect(Rect(X + Shift, Y, X + Shift + 2, Y + 1), ColorBlack);
    end;

  AssertAngle('Columns and table', Angle, Detect);
  AssertOutcome('Columns and table', sdoDetected);
end;

procedure TTestSkewDetection.TestDetails;
const
  Angle = 2;
var
  Details: TSkewDetectionDetails;
  Plain, WithDetails: Double;
  I, AngleIndex, DistanceIndex: Integer;
  Sum: Int64;
  X1, Y1, X2, Y2: Double;
  Area: TRect;
begin
  DrawTextLines(Angle, Rect(60, 60, 540, 740));
  Area := Rect(20, 30, 580, 770);

  Plain := Detect(10, 0.1, @Area);
  FillChar(FStats, SizeOf(FStats), 0);
  Details := Default(TSkewDetectionDetails);
  WithDetails := CalcRotationAngle(10, 0.1, Threshold, FImage.Width, FImage.Height,
    FImage.Bits, @Area, @FStats, @Details);
  // Details do not change the result
  AssertEquals('same angle', Plain, WithDetails);
  AssertEquals('skew angle', WithDetails, Details.SkewAngle);

  AssertEquals('detection rect', Area, Details.DetectionRect);
  AssertEquals('angle start', -10.0, Details.AngleStart);
  AssertEquals('angle step', 0.1, Details.AngleStep);
  AssertTrue('angle count', Details.AngleCount = 201);
  AssertFalse('perpendicular distance', Details.AxisDistance);
  AssertTrue('accumulator size', Length(Details.Accumulator) = FStats.AccumulatorSize);
  AssertTrue('accumulator layout', Int64(Details.AngleCount) * Details.DistanceCount = FStats.AccumulatorSize);
  AssertTrue('scores', Length(Details.AngleScores) = Details.AngleCount);
  AssertEquals('peak angle', FStats.PeakAngle, Details.PeakAngle);
  AssertTrue('tolerance', Abs(Details.Tolerance - 0.5) < 1E-6);

  // Every tested pixel votes once for every angle
  for AngleIndex := 0 to Details.AngleCount - 1 do
  begin
    Sum := 0;
    for DistanceIndex := 0 to Details.DistanceCount - 1 do
      Inc(Sum, Details.Accumulator[AngleIndex * Details.DistanceCount + DistanceIndex]);
    AssertTrue('votes of angle ' + IntToStr(AngleIndex), Sum = FStats.TestedPixels);
  end;

  AssertTrue('best lines', Length(Details.BestLines) = 20);
  for I := 0 to High(Details.BestLines) do
  begin
    AssertTrue('line at peak', Details.BestLines[I].AtPeak);
    AssertAngle('line angle', Angle, Details.BestLines[I].Angle, 0.5);
    if I > 0 then
      AssertTrue('best first', Details.BestLines[I].Votes <= Details.BestLines[I - 1].Votes);
    AssertTrue('votes', Details.BestLines[I].Votes = Details.Accumulator[
      Round((Details.BestLines[I].Angle - Details.AngleStart) / Details.AngleStep) * Details.DistanceCount +
      Round(Details.BestLines[I].Distance - Details.MinDistance)]);

    // Lines go across the detection area with the skew of the text
    GetSkewLineEnds(Details, Details.BestLines[I], X1, Y1, X2, Y2);
    AssertTrue('left end', Abs(X1 - Area.Left) < 1E-9);
    AssertTrue('right end', Abs(X2 - Area.Right) < 1E-9);
    AssertAngle('line slope', Details.BestLines[I].Angle, ArcTan2(Y2 - Y1, X2 - X1) * 180 / Pi, 1E-6);
    AssertTrue('line through text', ((Y1 + Y2) / 2 > 60) and ((Y1 + Y2) / 2 < 740));
  end;
  AssertTrue('lines at peak', FStats.LinesAtPeak = 20);
end;

procedure TTestSkewDetection.TestDetailsAxisDistance;
const
  Angle = -25;
var
  Details: TSkewDetectionDetails;
  I, Count: Integer;
  X1, Y1, X2, Y2: Double;
begin
  // Max angle over 20: distance is measured along the dominant axis
  DrawTextLines(Angle, Rect(60, 60, 540, 740));
  Details := Default(TSkewDetectionDetails);
  CalcRotationAngle(30, 0.5, Threshold, FImage.Width, FImage.Height, FImage.Bits, nil, @FStats, @Details);
  AssertTrue('axis distance', Details.AxisDistance);
  Count := 0;
  for I := 0 to High(Details.BestLines) do
    if Details.BestLines[I].AtPeak then
    begin
      Inc(Count);
      GetSkewLineEnds(Details, Details.BestLines[I], X1, Y1, X2, Y2);
      AssertAngle('line slope', Details.BestLines[I].Angle, ArcTan2(Y2 - Y1, X2 - X1) * 180 / Pi, 1E-6);
      // Distance is the Y where the line crosses the left edge of the area
      AssertTrue('crosses the axis', Abs(Details.BestLines[I].Distance + 0.5 - Y1) < 1E-6);
      AssertTrue('line through text', ((Y1 + Y2) / 2 > 60) and ((Y1 + Y2) / 2 < 740));
    end;
  AssertTrue('lines at peak', Count >= 3);
end;

{ TTestContentDetection }

function TTestContentDetection.DetectContent(SearchRect: PRect): Boolean;
begin
  Result := DetectContentRect(FImage.ImageDataPointer^, Threshold, FContentRect, SearchRect);
end;

procedure TTestContentDetection.AssertContentRect(const AMessage: string; const Expected: TRect; Tolerance: Integer);
begin
  AssertTrue(
    Format('%s: content rect [%d,%d,%d,%d] does not match [%d,%d,%d,%d] (tolerance %d)',
      [AMessage, FContentRect.Left, FContentRect.Top, FContentRect.Right, FContentRect.Bottom,
       Expected.Left, Expected.Top, Expected.Right, Expected.Bottom, Tolerance]),
    (FContentRect.Left <= Expected.Left) and (FContentRect.Left >= Expected.Left - Tolerance) and
    (FContentRect.Top <= Expected.Top) and (FContentRect.Top >= Expected.Top - Tolerance) and
    (FContentRect.Right >= Expected.Right) and (FContentRect.Right <= Expected.Right + Tolerance) and
    (FContentRect.Bottom >= Expected.Bottom) and (FContentRect.Bottom <= Expected.Bottom + Tolerance));
end;

procedure TTestContentDetection.TestBlankPage;
begin
  AssertFalse('Blank page', DetectContent);
  AssertEquals('Null rect', NullRect, FContentRect);
end;

procedure TTestContentDetection.TestTextBlock;
begin
  FImage.FillRect(Rect(200, 300, 400, 500), ColorBlack);
  AssertTrue('Solid block', DetectContent);
  AssertContentRect('Solid block', Rect(200, 300, 400, 500));

  FImage.Fill(ColorWhite);
  DrawTextLines(0, Rect(100, 150, 500, 650));
  AssertTrue('Text', DetectContent);
  // First base line is one line height below the top of the area, glyphs are up to 14 px tall
  AssertContentRect('Text', Rect(100, 150 + 24 - 10, 480, 630), 24);
end;

procedure TTestContentDetection.TestDustIsIgnored;
begin
  DrawDots(60);
  AssertFalse('Only dust', DetectContent);

  FImage.FillRect(Rect(200, 300, 400, 500), ColorBlack);
  AssertTrue('Block and dust', DetectContent);
  AssertContentRect('Block and dust', Rect(200, 300, 400, 500));
end;

procedure TTestContentDetection.TestEmptyPageOnBed;
begin
  // Empty white page on black scanner bed
  DrawBedAround(Rect(50, 40, 560, 770));
  AssertFalse('Empty page on bed', DetectContent);

  // Bed only on some sides
  FImage.Fill(ColorWhite);
  FImage.FillRect(Rect(0, 0, PageWidth, 30), ColorBlack);
  FImage.FillRect(Rect(0, 0, 45, PageHeight), ColorBlack);
  AssertFalse('Empty page in the corner of bed', DetectContent);

  // All black
  FImage.Fill(ColorBlack);
  AssertFalse('All black', DetectContent);
end;

procedure TTestContentDetection.TestTextPageOnBed;
begin
  DrawTextLines(0, Rect(150, 150, 450, 650));
  DrawBedAround(Rect(50, 40, 560, 770));
  AssertTrue('Text page on bed', DetectContent);
  AssertContentRect('Text page on bed', Rect(150, 150 + 24 - 10, 430, 630), 24);
end;

procedure TTestContentDetection.TestSearchRect;
var
  SearchRect: TRect;
begin
  FImage.FillRect(Rect(100, 100, 200, 200), ColorBlack);
  FImage.FillRect(Rect(350, 500, 500, 700), ColorBlack);

  AssertTrue('Whole page', DetectContent);
  AssertContentRect('Whole page', Rect(100, 100, 500, 700));

  SearchRect := Rect(300, 400, 600, 800);
  AssertTrue('Lower right part', DetectContent(@SearchRect));
  AssertContentRect('Lower right part', Rect(350, 500, 500, 700));

  // Blocks touching the edge of search area are not content (like the scanner bed)
  SearchRect := Rect(150, 150, 300, 400);
  AssertFalse('Block reaching over the edge', DetectContent(@SearchRect));

  SearchRect := Rect(220, 220, 340, 480);
  AssertFalse('Empty part', DetectContent(@SearchRect));

  // Search area outside of the image
  SearchRect := Rect(700, 900, 800, 1000);
  AssertFalse('Outside', DetectContent(@SearchRect));
end;

procedure TTestContentDetection.TestPictureOverPageEdge;
begin
  // Dark picture reaching over the edge of the page is taken as the scanner bed
  // and is left out, the text is found
  DrawTextLines(0, Rect(100, 150, 400, 450));
  FImage.FillRect(Rect(450, 300, PageWidth, 500), ColorBlack);
  AssertTrue('Text with picture over the edge', DetectContent);
  // Last base line is at 438
  AssertContentRect('Text with picture over the edge', Rect(100, 150 + 24 - 10, 380, 438), 24);
end;

procedure TTestContentDetection.TestContentInCorner;
begin
  // Small block of text in the corner, close to the edges but not touching them
  DrawTextLines(0, Rect(12, 8, 200, 104));
  AssertTrue('Text in corner', DetectContent);
  AssertContentRect('Text in corner', Rect(12, 8 + 24 - 14, 180, 104), 24);
end;

initialization
  RegisterTest(TTestSkewDetection);
  RegisterTest(TTestContentDetection);
end.
