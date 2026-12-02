unit TestCmdLineArgs;

interface

uses
  Types, Classes, SysUtils,
  DeskewTestUtils,
  Utils,
  ImagingUtility,
  CmdLineOptions;

type
  TTestCmdLineOptions = class(TDeskewTestCase)
  private
    FCmdOptions: TCmdLineOptions;

    procedure AssertParseSuccesAndEmptyError(const ParseResult: Boolean; const AMessage: string = '');
    procedure AssertParseFailAndErrorContains(const ParseResult: Boolean; const ErrorMsgPart: string;
      const AMessage: string = '');

  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // Test basics
    procedure TestParsing;
    procedure TestDefaults;
    procedure TestHelp;

    // Test input and output
    procedure TestInputOnly;
    procedure TestInputOutput;

    // Test numerical options
    procedure TestMaxAngle;
    procedure TestAngleStep;
    procedure TestSkipAngle;
    procedure TestDpiOverride;

    // Test more complex params
    procedure TestThreshold;
    procedure TestResamplingFilter;
    procedure TestOutputFormat;
    procedure TestBackgroundColor;
    procedure TestCompression;
    procedure TestTiffCompressionFromInput;

    // Test flags
    procedure TestOperationalFlags;
    procedure TestInfoFlags;
    procedure TestJsonReportFlags;
    procedure TestJsonReportFileName;
    procedure TestOutputDirectory;
    procedure TestParametersToJson;
    procedure TestParametersTextIgnoresLocale;

    // Test content area
    procedure TestContentRect;
    procedure TestContentMargins;
    procedure TestCalcDetectionRect;

    // Numbers that are not finite, limits of the content area values
    procedure TestNonFiniteNumbers;
    procedure TestContentValueLimits;
  end;

implementation

uses
  Math, StrUtils,
{$IFDEF FPC}
  fpcunit,
{$ENDIF}
  ImageUtils, ImagingTypes, Imaging, ImagingTiff;

procedure TTestCmdLineOptions.AssertParseSuccesAndEmptyError(const ParseResult: Boolean; const AMessage: string);
var
  Prefix: string;
begin
  Prefix := Iff(AMessage = '', '', AMessage + ': ');
  AssertTrue(Prefix + 'Parse, ErrorMsg: ' + FCmdOptions.ErrorMessage, ParseResult {$IFDEF FPC}, CallerAddr{$ENDIF});
  AssertTrue(Prefix + 'IsValid', FCmdOptions.IsValid {$IFDEF FPC}, CallerAddr{$ENDIF});
  AssertTrue(Prefix + 'Error Message Empty', '' = FCmdOptions.ErrorMessage {$IFDEF FPC}, CallerAddr{$ENDIF});
end;

procedure TTestCmdLineOptions.AssertParseFailAndErrorContains(const ParseResult: Boolean; const ErrorMsgPart: string;
  const AMessage: string = '');
var
  Prefix: string;
begin
  Prefix := Iff(AMessage = '', '', AMessage + ': ');
  AssertFalse(Prefix + 'Parse, ErrorMsg: ' + FCmdOptions.ErrorMessage, ParseResult {$IFDEF FPC}, CallerAddr{$ENDIF});
  AssertFalse(Prefix + 'IsValid', FCmdOptions.IsValid {$IFDEF FPC}, CallerAddr{$ENDIF});
  AssertTrue(Prefix + 'Error Message Contains "' + ErrorMsgPart + '" in "' + FCmdOptions.ErrorMessage + '"',
             ContainsText(FCmdOptions.ErrorMessage, ErrorMsgPart) {$IFDEF FPC}, CallerAddr{$ENDIF});
end;

procedure TTestCmdLineOptions.SetUp;
begin
  FCmdOptions := TCmdLineOptions.Create;
end;

procedure TTestCmdLineOptions.TearDown;
begin
  FCmdOptions.Free;
end;

procedure TTestCmdLineOptions.TestParsing;
var
  ParseResult: Boolean;
begin
  ParseResult := FCmdOptions.Parse(['-z', '123', 'in.jpg']);
  AssertParseFailAndErrorContains(ParseResult, 'Unknown parameter: -z', 'Unknown parameter');

  ParseResult := FCmdOptions.Parse(['-A', '123', 'in.jpg']);
  AssertParseFailAndErrorContains(ParseResult, 'Unknown parameter: -A', 'Unknown parameter - uppercase of known');

  ParseResult := FCmdOptions.Parse(['in.jpg', '-a']);
  AssertParseFailAndErrorContains(ParseResult, 'Missing value for parameter: -a', 'Missing value');

  // Unknown parameter without a value is still unknown, not missing a value
  ParseResult := FCmdOptions.Parse(['-x']);
  AssertParseFailAndErrorContains(ParseResult, 'Unknown parameter: -x', 'Unknown parameter alone');
  ParseResult := FCmdOptions.Parse(['in.jpg', '--verbose']);
  AssertParseFailAndErrorContains(ParseResult, 'Unknown parameter: --verbose', 'Unknown parameter last');

  ParseResult := FCmdOptions.Parse(['in.jpg', '-a', '1']);
  AssertParseSuccesAndEmptyError(ParseResult, 'Param after input');
end;

procedure TTestCmdLineOptions.TestDefaults;
begin
  // Check default values set in the constructor - no parsing needed
  AssertEquals('Default MaxAngle', DefaultMaxAngle, FCmdOptions.MaxAngle);
  AssertEquals('Default SkipAngle', DefaultSkipAngle, FCmdOptions.SkipAngle);
  AssertEquals('Default Threshold Level', DefaultThreshold, FCmdOptions.ThresholdLevel);
  AssertTrue('Default Threshold Method', tmOtsu = FCmdOptions.ThresholdingMethod);
  AssertTrue('Default Resampling Filter', rfLinear = FCmdOptions.ResamplingFilter);
  AssertEquals('Default Background Color', $FF000000, FCmdOptions.BackgroundColor);
  AssertTrue('Default Output Format', ifUnknown = FCmdOptions.ForcedOutputFormat);
  AssertEquals('Default DPI Override', 0, FCmdOptions.DpiOverride);
  AssertEquals('Default JPEG Quality', -1, FCmdOptions.JpegCompressionQuality);
  AssertEquals('Default TIFF Compression', -1, FCmdOptions.TiffCompressionScheme);
  AssertTrue('Default OperationalFlags empty', FCmdOptions.OperationalFlags = []);
  AssertFalse('Default AutoContentRect', FCmdOptions.AutoContentRect);
  AssertEquals('Default Input File Empty', '', FCmdOptions.InputFileName);
  AssertEquals('Default Output File Empty', '', FCmdOptions.OutputFileName);
  AssertEquals('Default Error Message Empty', '', FCmdOptions.ErrorMessage);

  AssertFalse('Default ShowStats', FCmdOptions.ShowDetectionStats);
  AssertFalse('Default ShowParams', FCmdOptions.ShowParams);
  AssertFalse('Default ShowTimings', FCmdOptions.ShowTimings);
  AssertFalse('Default SaveWorkImage', FCmdOptions.SaveWorkImage);

  AssertFalse('Default IsValid (not parsed)', FCmdOptions.IsValid);
end;

procedure TTestCmdLineOptions.TestHelp;
begin
  AssertFalse('Help not requested by default', FCmdOptions.HelpRequested);

  AssertTrue('-h', FCmdOptions.Parse(['-h']));
  AssertTrue('-h requested', FCmdOptions.HelpRequested);
  AssertEquals('-h error message empty', '', FCmdOptions.ErrorMessage);

  AssertTrue('--help', FCmdOptions.Parse(['--help']));
  AssertTrue('--help requested', FCmdOptions.HelpRequested);
  AssertTrue('-?', FCmdOptions.Parse(['-?']));
  AssertTrue('-? requested', FCmdOptions.HelpRequested);

  // Other parameters do not matter, not even the wrong ones
  AssertTrue('-h with others', FCmdOptions.Parse(['in.png', '-a', '5', '-h', '-x']));
  AssertTrue('-h with others requested', FCmdOptions.HelpRequested);

  // Help flag is reset by next parsing
  AssertTrue('No help', FCmdOptions.Parse(['in.png']));
  AssertFalse('No help requested', FCmdOptions.HelpRequested);

  // Value of another parameter is not a help request
  AssertTrue('Help as value', FCmdOptions.Parse(['-o', '-h', 'in.png']));
  AssertFalse('Help as value not requested', FCmdOptions.HelpRequested);
  AssertEquals('Help as value', '-h', FCmdOptions.OutputFileName);
end;

procedure TTestCmdLineOptions.TestInputOnly;
var
  ParseResult: Boolean;
  Input: string;
  ExpectedOutput: string;
begin
  Input := 'input.jpg';
  ExpectedOutput := EnsureTrailingPathDelimiter(ExtractFileDir(Input)) +
                   'deskewed-' + ChangeFileExt(ExtractFileName(Input), '.png');

  ParseResult := FCmdOptions.Parse([Input]);
  AssertParseSuccesAndEmptyError(ParseResult, 'Just input');

  AssertEquals('Input File Name Set', Input, FCmdOptions.InputFileName);
  AssertEquals('Output File Name Derived', ExpectedOutput, FCmdOptions.OutputFileName);

  ParseResult := FCmdOptions.Parse(['"input with space.png"']);
  AssertParseSuccesAndEmptyError(ParseResult, 'Input with space');
  AssertEquals('"input with space.png"', FCmdOptions.InputFileName);

  // Check bad inputs
  ParseResult := FCmdOptions.Parse(['-o', 'out.png']);
  AssertParseFailAndErrorContains(ParseResult, 'No input file given');

  ParseResult := FCmdOptions.Parse(['in1.png', 'in2.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Multiple input files specified (in2.png, in1.png)');
end;

procedure TTestCmdLineOptions.TestInputOutput;
var
  ParseResult: Boolean;
begin
  ParseResult := FCmdOptions.Parse(['-o', 'output.tif', 'input.jpg']);
  AssertParseSuccesAndEmptyError(ParseResult);

  AssertEquals('Input File Name Set', 'input.jpg', FCmdOptions.InputFileName);
  AssertEquals('Output File Name Set', 'output.tif', FCmdOptions.OutputFileName);

  ParseResult := FCmdOptions.Parse(['-o', '../dir/output.tif', '../other-dir/input.jpg']);
  AssertParseSuccesAndEmptyError(ParseResult, 'Folders');
  AssertEquals('../other-dir/input.jpg', FCmdOptions.InputFileName);
  AssertEquals('../dir/output.tif', FCmdOptions.OutputFileName);

  ParseResult := FCmdOptions.Parse(['-o', '"output with space.png"', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'Output with space');
  AssertEquals('"output with space.png"', FCmdOptions.OutputFileName);
end;

procedure TTestCmdLineOptions.TestMaxAngle;
var
  ParseResult: Boolean;
begin
  ParseResult := FCmdOptions.Parse(['-a', '5.7', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult);
  AssertEquals('MaxAngle Set', 5.7, FCmdOptions.MaxAngle);

  ParseResult := FCmdOptions.Parse(['-a', '90', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'Largest');
  AssertEquals('MaxAngle largest', 90, FCmdOptions.MaxAngle);

  ParseResult := FCmdOptions.Parse(['-a', 'not_a_number', 'in.jpg']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid value for max angle parameter', 'Invalid value');
  AssertParseFailAndErrorContains(ParseResult, ': not_a_number', 'Invalid value shown');
  ParseResult := FCmdOptions.Parse(['-a', '0', 'in.jpg']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid value for max angle parameter', 'Zero');
  ParseResult := FCmdOptions.Parse(['-a', '-5', 'in.jpg']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid value for max angle parameter', 'Negative');
  ParseResult := FCmdOptions.Parse(['-a', '90.5', 'in.jpg']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid value for max angle parameter', 'Too large');
end;

procedure TTestCmdLineOptions.TestAngleStep;
var
  ParseResult: Boolean;
begin
  ParseResult := FCmdOptions.Parse(['-d', '0.01', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult);
  AssertEquals('AngleStep Set', 0.01, FCmdOptions.AngleStep);

  ParseResult := FCmdOptions.Parse(['-d', '5', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'Largest');
  AssertEquals('AngleStep largest', 5, FCmdOptions.AngleStep);

  ParseResult := FCmdOptions.Parse(['-d', '0.001', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid value for angle step parameter', 'Too small');
  ParseResult := FCmdOptions.Parse(['-d', '5.5', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid value for angle step parameter', 'Too large');
  ParseResult := FCmdOptions.Parse(['-d', 'step', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid value for angle step parameter', 'Not a number');
end;

procedure TTestCmdLineOptions.TestSkipAngle;
var
  ParseResult: Boolean;
begin
  ParseResult := FCmdOptions.Parse(['-l', '0.5', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult);
  AssertEquals('SkipAngle Set', 0.5, FCmdOptions.SkipAngle);

  ParseResult := FCmdOptions.Parse(['-l', '0', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'Zero');
  AssertEquals('SkipAngle zero', 0, FCmdOptions.SkipAngle);

  ParseResult := FCmdOptions.Parse(['-l', '-0.1', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid value for skip angle parameter', 'Negative');
  ParseResult := FCmdOptions.Parse(['-l', '100', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid value for skip angle parameter', 'Too large');
  ParseResult := FCmdOptions.Parse(['-l', '1,5', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid value for skip angle parameter', 'Decimal comma');
end;

procedure TTestCmdLineOptions.TestDpiOverride;
var
  ParseResult: Boolean;
begin
  ParseResult := FCmdOptions.Parse(['-p', '300', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult);
  AssertEquals('DPI Override Set', 300, FCmdOptions.DpiOverride);

  ParseResult := FCmdOptions.Parse(['-p', '0', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid value for DPI override parameter', 'Zero');
  ParseResult := FCmdOptions.Parse(['-p', '72.5', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid value for DPI override parameter', 'Float');
end;

procedure TTestCmdLineOptions.TestThreshold;
var
  ParseResult: Boolean;
begin
  ParseResult := FCmdOptions.Parse(['-t', '99', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'Threshold explicit');
  AssertTrue('Threshold Method Explicit', tmExplicit = FCmdOptions.ThresholdingMethod);
  AssertEquals('Threshold Level Set', 99, FCmdOptions.ThresholdLevel);

  ParseResult := FCmdOptions.Parse(['-t', 'a', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'Threshold auto');
  AssertTrue('Threshold Method Auto', tmOtsu = FCmdOptions.ThresholdingMethod);

  ParseResult := FCmdOptions.Parse(['-t', '1', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'Threshold lowest');
  ParseResult := FCmdOptions.Parse(['-t', '255', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'Threshold highest');
  AssertEquals('Threshold Level highest', 255, FCmdOptions.ThresholdLevel);

  ParseResult := FCmdOptions.Parse(['-t', 'x', 'in.jpg']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid value for threshold parameter', 'Invalid value - char');
  AssertParseFailAndErrorContains(ParseResult, ': x', 'Invalid value - char shown');

  ParseResult := FCmdOptions.Parse(['-t', '55.55', 'in.jpg']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid value for threshold parameter', 'Invalid value - float');

  // No pixel is darker than 0 and levels end with 255
  ParseResult := FCmdOptions.Parse(['-t', '0', 'in.jpg']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid value for threshold parameter', 'Invalid value - zero');
  ParseResult := FCmdOptions.Parse(['-t', '256', 'in.jpg']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid value for threshold parameter', 'Invalid value - too high');
  ParseResult := FCmdOptions.Parse(['-t', '-20', 'in.jpg']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid value for threshold parameter', 'Invalid value - negative');
end;

procedure TTestCmdLineOptions.TestResamplingFilter;
const
  Names: array[TResamplingFilter] of string = ('nearest', 'linear', 'cubic', 'lanczos');
var
  ParseResult: Boolean;
  Filter: TResamplingFilter;
begin
  for Filter := Low(TResamplingFilter) to High(TResamplingFilter) do
  begin
    ParseResult := FCmdOptions.Parse(['-q', Names[Filter], 'in.png']);
    AssertParseSuccesAndEmptyError(ParseResult, 'Filter parse: ' + Names[Filter]);
    AssertTrue('Filter value: ' + Names[Filter], Filter = FCmdOptions.ResamplingFilter);
  end;

  ParseResult := FCmdOptions.Parse(['-q', 'ujo', 'in.jpg']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid value for resampling filter parameter: ujo', 'Invalid filter');
end;

procedure TTestCmdLineOptions.TestOutputFormat;
const
  Count = 4;
  Names: array[1..Count] of string = ('b1', 'g8', 'rgb24', 'rgba32');
  Formats: array[1..Count] of TImageFormat = (ifBinary, ifGray8, ifR8G8B8, ifA8R8G8B8);
var
  ParseResult: Boolean;
  I: Integer;
begin
  for I := Low(Formats) to High(Formats) do
  begin
    ParseResult := FCmdOptions.Parse(['-f', Names[I], 'in.png']);
    AssertParseSuccesAndEmptyError(ParseResult, 'Format parse: ' + Names[I]);
    AssertTrue('Format value: ' + Names[I], Formats[I] = FCmdOptions.ForcedOutputFormat);
  end;

  ParseResult := FCmdOptions.Parse(['-f', 'g64', 'in.jpg']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid value for format parameter: g64', 'Invalid format');
end;

procedure TTestCmdLineOptions.TestBackgroundColor;
const
  Count = 8;
  Strings: array[1..Count] of string = (
     'FF8000',      'C0', '8000FF80',      '1',    'FF80', 'AFF0080',       '0', '00000000');
  Colors: array[1..Count] of TColor32 = (
    $FFFF8000, $FFC0C0C0, $8000FF80, $FF010101, $FF00FF80, $0AFF0080, $FF000000, $00000000);
  Invalids: array[1..8] of string = (
    'GGG', 'white', '123456789', '-FF', '35.2',
    // No C, Pascal, or HTML prefixes
    '0xff', '$ff', '#ff');
var
  ParseResult: Boolean;
  I: Integer;
begin
  for I := Low(Colors) to High(Colors) do
  begin
    ParseResult := FCmdOptions.Parse(['-b', Strings[I], 'in.png']);
    AssertParseSuccesAndEmptyError(ParseResult, 'Color parse: ' + Strings[I]);
    AssertEquals('Color value: ' + Strings[I], Colors[I], FCmdOptions.BackgroundColor);
  end;

  for I := Low(Invalids) to High(Invalids) do
  begin
    ParseResult := FCmdOptions.Parse(['-b', Invalids[I], 'in.jpg']);
    AssertParseFailAndErrorContains(ParseResult,
      'Invalid value for background color parameter: ' + Invalids[I],
      'Invalid color: ' + Invalids[I]);
  end;
end;

procedure TTestCmdLineOptions.TestCompression;
const
  Count = 5;
  TiffNames: array[1..Count] of string = ('g4', 'rle', 'input', 'none', 'input-lossless');
  TiffValues: array[1..Count] of Integer = (TiffCompressionOptionGroup4, TiffCompressionOptionPackbitsRle,
    TiffCompressionOptionAsInput, TiffCompressionOptionNone, TiffCompressionOptionAsInputLossless);
var
  ParseResult: Boolean;
  I: Integer;
begin
  ParseResult := FCmdOptions.Parse(['-c', 'j85', 'in.jpg']);
  AssertParseSuccesAndEmptyError(ParseResult, 'JPEG only: parse');
  AssertEquals('JPEG only: value', 85, FCmdOptions.JpegCompressionQuality);
  AssertEquals('JPEG only: TIFF stays default', -1, FCmdOptions.TiffCompressionScheme);

  for I := Low(TiffNames) to High(TiffNames) do
  begin
    ParseResult := FCmdOptions.Parse(['-c', 't' + TiffNames[I], 'in.png']);
    AssertParseSuccesAndEmptyError(ParseResult, 'TIFF only: parse ' + TiffNames[I]);
    AssertEquals('TIFF only: value ' + TiffNames[I], TiffValues[I], FCmdOptions.TiffCompressionScheme);
    AssertEquals('TIFF only: JPEG stays default', -1, FCmdOptions.JpegCompressionQuality);
  end;

  ParseResult := FCmdOptions.Parse(['-c', 'j90,tDEFLATE', 'in.jpg']);  // Uppercase ok
  AssertParseSuccesAndEmptyError(ParseResult, 'Combined J+T: parse');
  AssertEquals('Combined J+T: JPEG Quality', 90, FCmdOptions.JpegCompressionQuality);
  AssertEquals('Combined J+T: TIFF Scheme', TiffCompressionOptionDeflate, FCmdOptions.TiffCompressionScheme);

  ParseResult := FCmdOptions.Parse(['-c', 'tjpeg,j75', 'in.jpg']);
  AssertParseSuccesAndEmptyError(ParseResult, 'Combined T+J: parse');
  AssertEquals('Combined T+J: JPEG Quality', 75, FCmdOptions.JpegCompressionQuality);
  AssertEquals('Combined T+J: TIFF Scheme', TiffCompressionOptionJpeg, FCmdOptions.TiffCompressionScheme);

  // Invalids
  ParseResult := FCmdOptions.Parse(['-c', 'jABC', 'in.jpg']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid JPEG output compression spec: abc', 'Invalid JPEG spec');
  ParseResult := FCmdOptions.Parse(['-c', 'j101', 'in.jpg']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid JPEG output compression spec: 101', 'Invalid JPEG spec');

  ParseResult := FCmdOptions.Parse(['-c', 'tXYZ', 'in.tif']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid TIFF output compression spec: XYZ', 'Invalid TIFF spec');

  ParseResult := FCmdOptions.Parse(['-c', 'x99', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid output file format spec: x99', 'Invalid param');

  ParseResult := FCmdOptions.Parse(['-c', 'j80,tBAD', 'in.png']); // valid JPEG, invalid TIFF
  AssertParseFailAndErrorContains(ParseResult, 'Invalid TIFF output compression spec: bad', 'Invalid partial');
  ParseResult := FCmdOptions.Parse(['-c', 'j80,trle,tlzw', 'in.png']); // 2x TIFF
  AssertParseFailAndErrorContains(ParseResult, 'TIFF output compression already set but received: lzw', 'Invalid 2x TIFF');
  ParseResult := FCmdOptions.Parse(['-c', 'j80,trle,j99', 'in.png']); // 2x JPEG
  AssertParseFailAndErrorContains(ParseResult, 'JPEG output compression already set but received: 99', 'Invalid 2x JPEG');
end;

procedure TTestCmdLineOptions.TestTiffCompressionFromInput;
const
  Count = 6;
  // Compression names as stored in metadata by TIFF loader
  InputNames: array[1..Count] of string = ('None', 'LZW', 'Deflate', 'Packbits RLE', 'JPEG', 'CCITT Group 4 Fax');
  Expected: array[1..Count] of Integer = (TiffCompressionOptionNone, TiffCompressionOptionLzw,
    TiffCompressionOptionDeflate, TiffCompressionOptionPackbitsRle, TiffCompressionOptionJpeg,
    TiffCompressionOptionGroup4);
  JpegIndex = 5;
var
  Meta: TMetadata;
  I, Scheme, Given: Integer;
  Replaced: Boolean;

  function Resolve(const Spec: string): Boolean;
  begin
    AssertParseSuccesAndEmptyError(FCmdOptions.Parse(['-c', Spec, 'in.tif']), Spec);
    Given := FCmdOptions.TiffCompressionScheme;
    Result := FCmdOptions.TryGetTiffCompressionFromMetadata(Meta, Scheme, Replaced);
    // The option itself stays as given, it is reported in the parameters
    AssertEquals(Spec + ': option unchanged', Given, FCmdOptions.TiffCompressionScheme);
  end;

begin
  Meta := TMetadata.Create;
  try
    for I := Low(InputNames) to High(InputNames) do
    begin
      Meta.ClearMetaItems;
      Meta.SetMetaItem(SMetaTiffCompressionName, InputNames[I]);

      AssertTrue('input: resolved for ' + InputNames[I], Resolve('tinput'));
      AssertEquals('input: scheme for ' + InputNames[I], Expected[I], Scheme);
      AssertFalse('input: nothing replaced for ' + InputNames[I], Replaced);

      AssertTrue('input-lossless: resolved for ' + InputNames[I], Resolve('tinput-lossless'));
      if I = JpegIndex then
      begin
        AssertEquals('input-lossless: JPEG => LZW', TiffCompressionOptionLzw, Scheme);
        AssertTrue('input-lossless: JPEG replaced', Replaced);
      end
      else
      begin
        AssertEquals('input-lossless: scheme for ' + InputNames[I], Expected[I], Scheme);
        AssertFalse('input-lossless: nothing replaced for ' + InputNames[I], Replaced);
      end;
    end;

    // Input scheme we cannot (or do not want to) write => default scheme
    Meta.ClearMetaItems;
    Meta.SetMetaItem(SMetaTiffCompressionName, 'Old JPEG');
    AssertFalse('input: unsupported scheme', Resolve('tinput'));
    AssertEquals('input: unsupported => default', -1, Scheme);
    AssertFalse('input-lossless: unsupported scheme', Resolve('tinput-lossless'));
    AssertEquals('input-lossless: unsupported => default', -1, Scheme);
    AssertFalse('unsupported: nothing replaced', Replaced);

    // Input without TIFF compression info (not a TIFF)
    Meta.ClearMetaItems;
    AssertFalse('input: no info', Resolve('tinput'));
    AssertEquals('input: no info => default', -1, Scheme);
    AssertFalse('input-lossless: no info', Resolve('tinput-lossless'));
    AssertEquals('input-lossless: no info => default', -1, Scheme);
  finally
    Meta.Free;
  end;
end;

procedure TTestCmdLineOptions.TestOperationalFlags;
var
  ParseResult: Boolean;
begin
  ParseResult := FCmdOptions.Parse(['-g', 'cd', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, '2 oper flags');
  AssertTrue('CropToInput set', ofCropToInput in FCmdOptions.OperationalFlags);
  AssertTrue('DetectOnly set', ofDetectOnly in FCmdOptions.OperationalFlags);

  ParseResult := FCmdOptions.Parse(['-g', 'd', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, '1 oper flag');
  AssertTrue('CropToInput !set', not (ofCropToInput in FCmdOptions.OperationalFlags));
  AssertTrue('DetectOnly set', ofDetectOnly in FCmdOptions.OperationalFlags);
  AssertTrue('ForceRotation !set', not (ofForceRotation in FCmdOptions.OperationalFlags));

  ParseResult := FCmdOptions.Parse(['-g', 'f', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'force flag');
  AssertTrue('Only ForceRotation set', FCmdOptions.OperationalFlags = [ofForceRotation]);

  ParseResult := FCmdOptions.Parse(['-g', 'fc', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'force + crop flags');
  AssertTrue('ForceRotation + CropToInput set', FCmdOptions.OperationalFlags = [ofForceRotation, ofCropToInput]);

  ParseResult := FCmdOptions.Parse(['-g', 'C', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'upper case flag');
  AssertTrue('Only CropToInput set', FCmdOptions.OperationalFlags = [ofCropToInput]);

  ParseResult := FCmdOptions.Parse(['-g', 'cxd', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Unknown operational flag "x"', 'unknown flag');
  ParseResult := FCmdOptions.Parse(['-g', 's', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Unknown operational flag "s"', 'info flag as operational');
end;

procedure TTestCmdLineOptions.TestInfoFlags;
var
  ParseResult: Boolean;
begin
  ParseResult := FCmdOptions.Parse(['-s', 'sptw', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, '4 stats flags');
  AssertTrue('Info: detection', FCmdOptions.ShowDetectionStats);
  AssertTrue('Info: params', FCmdOptions.ShowParams);
  AssertTrue('Info: timings', FCmdOptions.ShowTimings);
  AssertTrue('Info: work-image', FCmdOptions.SaveWorkImage);

  ParseResult := FCmdOptions.Parse(['-s', 't', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, '1 stats flag');
  AssertFalse('Info: !detection', FCmdOptions.ShowDetectionStats);
  AssertFalse('Info: !params', FCmdOptions.ShowParams);
  AssertTrue('Info: timings only', FCmdOptions.ShowTimings);
  AssertFalse('Info: !work-image', FCmdOptions.SaveWorkImage);
  AssertFalse('Info: !json', FCmdOptions.JsonToStdOut);
  AssertFalse('Info: !json file', FCmdOptions.JsonReportFile);
  AssertFalse('Info: !libraries', FCmdOptions.ShowLibraries);

  ParseResult := FCmdOptions.Parse(['-s', 'h', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'debug output flag');
  AssertTrue('Info: debug output', FCmdOptions.SaveDebugOutput);
  AssertFalse('Info: !work-image with debug output', FCmdOptions.SaveWorkImage);
  ParseResult := FCmdOptions.Parse(['-s', 't', 'in.png']);
  AssertFalse('Info: !debug output', FCmdOptions.SaveDebugOutput);

  ParseResult := FCmdOptions.Parse(['-s', 'lt', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'libraries flag');
  AssertTrue('Info: libraries', FCmdOptions.ShowLibraries);
  AssertTrue('Info: timings with libraries', FCmdOptions.ShowTimings);
  AssertFalse('Info: !params with libraries', FCmdOptions.ShowParams);

  ParseResult := FCmdOptions.Parse(['-s', 'sq', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Unknown info flag "q"', 'unknown flag');
  ParseResult := FCmdOptions.Parse(['-s', 'd', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Unknown info flag "d"', 'operational flag as info');
end;

procedure TTestCmdLineOptions.TestJsonReportFlags;
var
  ParseResult: Boolean;
begin
  ParseResult := FCmdOptions.Parse(['in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'no flags');
  AssertFalse('default: !json', FCmdOptions.JsonToStdOut);
  AssertFalse('default: !json file', FCmdOptions.JsonReportFile);

  ParseResult := FCmdOptions.Parse(['-s', 'j', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'j');
  AssertTrue('j: json', FCmdOptions.JsonToStdOut);
  AssertFalse('j: !json file', FCmdOptions.JsonReportFile);

  ParseResult := FCmdOptions.Parse(['-s', 'r', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'r');
  AssertFalse('r: !json', FCmdOptions.JsonToStdOut);
  AssertTrue('r: json file', FCmdOptions.JsonReportFile);

  ParseResult := FCmdOptions.Parse(['in.png', '-s', 'rtj']);
  AssertParseSuccesAndEmptyError(ParseResult, 'rtj');
  AssertTrue('rtj: json', FCmdOptions.JsonToStdOut);
  AssertTrue('rtj: json file', FCmdOptions.JsonReportFile);
  AssertTrue('rtj: timings', FCmdOptions.ShowTimings);
  AssertFalse('rtj: !detection', FCmdOptions.ShowDetectionStats);

  // Flags are reset by the next parsing
  ParseResult := FCmdOptions.Parse(['-s', 's', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 's');
  AssertFalse('s: !json', FCmdOptions.JsonToStdOut);
  AssertFalse('s: !json file', FCmdOptions.JsonReportFile);

  // Where to report must be known also when parsing fails before it gets to "-s"
  ParseResult := FCmdOptions.Parse(['-x', '1', '-s', 'j', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Unknown parameter: -x', 'error before -s');
  AssertTrue('error before -s: json', FCmdOptions.JsonToStdOut);
  AssertFalse('error before -s: !json file', FCmdOptions.JsonReportFile);

  ParseResult := FCmdOptions.Parse(['-a', '100', 'in.png', '-s', 'jr']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid value', 'bad angle before -s');
  AssertTrue('bad angle before -s: json', FCmdOptions.JsonToStdOut);
  AssertTrue('bad angle before -s: json file', FCmdOptions.JsonReportFile);

  ParseResult := FCmdOptions.Parse(['-s', 'jq', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Unknown info flag "q"', 'unknown flag with j');
  AssertTrue('unknown flag with j: json', FCmdOptions.JsonToStdOut);

  // Not a value of "-s"
  ParseResult := FCmdOptions.Parse(['-o', 'j.png', 'r.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'file names');
  AssertFalse('file names: !json', FCmdOptions.JsonToStdOut);
  AssertFalse('file names: !json file', FCmdOptions.JsonReportFile);
end;

procedure TTestCmdLineOptions.TestJsonReportFileName;
var
  ParseResult: Boolean;
  DefaultOutput: string;
begin
  ParseResult := FCmdOptions.Parse(['-s', 'r', '-o', 'out.tif', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'explicit output');
  AssertEquals('explicit output', 'out.tif.json', FCmdOptions.JsonReportFileName);

  // Output files of different formats do not share the report
  ParseResult := FCmdOptions.Parse(['-s', 'r', '-o', 'out.png', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'explicit output 2');
  AssertEquals('explicit output 2', 'out.png.json', FCmdOptions.JsonReportFileName);

  DefaultOutput := EnsureTrailingPathDelimiter(ExtractFileDir('input.jpg')) + 'deskewed-input.png';
  ParseResult := FCmdOptions.Parse(['-s', 'r', 'input.jpg']);
  AssertParseSuccesAndEmptyError(ParseResult, 'default output');
  AssertEquals('default output', DefaultOutput + '.json', FCmdOptions.JsonReportFileName);

  // The same name in detect only mode where no output image is written
  ParseResult := FCmdOptions.Parse(['-s', 'r', '-g', 'd', 'input.jpg']);
  AssertParseSuccesAndEmptyError(ParseResult, 'detect only');
  AssertEquals('detect only', DefaultOutput + '.json', FCmdOptions.JsonReportFileName);

  ParseResult := FCmdOptions.Parse(['-s', 'r', '-g', 'd', '-o', 'out.tif', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'detect only, explicit output');
  AssertEquals('detect only, explicit output', 'out.tif.json', FCmdOptions.JsonReportFileName);

  // No output name is known when the parsing fails early
  ParseResult := FCmdOptions.Parse(['-s', 'r', '-x', '1', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Unknown parameter', 'bad parameter');
  AssertEquals('bad parameter', '', FCmdOptions.JsonReportFileName);
end;

procedure TTestCmdLineOptions.TestOutputDirectory;
var
  ParseResult: Boolean;
  CurrentDir: string;
begin
  // Ends with a delimiter, does not have to exist: input file name in that directory
  ParseResult := FCmdOptions.Parse(['-s', 'rw', '-o', 'reports/', 'scans/in.tif']);
  AssertParseSuccesAndEmptyError(ParseResult, 'dir with slash');
  AssertEquals('dir with slash: dir', 'reports/', FCmdOptions.OutputDir);
  AssertEquals('dir with slash: output file', 'reports/in.tif', FCmdOptions.OutputFileName);
  AssertEquals('dir with slash: report', 'reports/in.tif.json', FCmdOptions.JsonReportFileName);
  AssertEquals('dir with slash: work image', 'reports/in.work.png', FCmdOptions.WorkImageFileName);

  ParseResult := FCmdOptions.Parse(['-o', 'reports' + PathDelim, 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'dir with delimiter');
  AssertEquals('dir with delimiter: output file', 'reports' + PathDelim + 'in.png', FCmdOptions.OutputFileName);

  // The same names in detect only mode, where only the report and work image are written
  ParseResult := FCmdOptions.Parse(['-s', 'rw', '-g', 'd', '-o', 'reports/', 'scans/in.tif']);
  AssertParseSuccesAndEmptyError(ParseResult, 'detect only');
  AssertEquals('detect only: report', 'reports/in.tif.json', FCmdOptions.JsonReportFileName);
  AssertEquals('detect only: work image', 'reports/in.work.png', FCmdOptions.WorkImageFileName);
  AssertEquals('detect only: hough image', 'reports/in.hough.png', FCmdOptions.HoughImageFileName);
  AssertEquals('detect only: lines image', 'reports/in.lines.png', FCmdOptions.LinesImageFileName);
  AssertEquals('detect only: debug json', 'reports/in.debug.json', FCmdOptions.DebugJsonFileName);

  // Existing directory without the delimiter
  CurrentDir := ExcludeTrailingPathDelimiter(GetCurrentDir);
  ParseResult := FCmdOptions.Parse(['-o', CurrentDir, 'scans/in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'existing dir');
  AssertEquals('existing dir: dir', CurrentDir + PathDelim, FCmdOptions.OutputDir);
  AssertEquals('existing dir: output file', CurrentDir + PathDelim + 'in.png', FCmdOptions.OutputFileName);

  // Folder of the input: output would be the input file itself
  ParseResult := FCmdOptions.Parse(['-o', 'scans/', 'scans/in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'the input would be overwritten', 'input folder');
  ParseResult := FCmdOptions.Parse(['-o', CurrentDir, 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'the input would be overwritten', 'input folder as existing dir');
  // Nothing is written over the input in detect only mode
  ParseResult := FCmdOptions.Parse(['-g', 'd', '-o', 'scans/', 'scans/in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'input folder in detect only');
  AssertEquals('input folder in detect only: report', 'scans/in.png.json', FCmdOptions.JsonReportFileName);

  // These must work as before: no output given, and a file name in the folder of the input
  ParseResult := FCmdOptions.Parse(['mydir/file.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'no output');
  AssertEquals('no output: dir', '', FCmdOptions.OutputDir);
  AssertEquals('no output: file', 'mydir' + PathDelim + 'deskewed-file.png', FCmdOptions.OutputFileName);

  ParseResult := FCmdOptions.Parse(['-o', 'mydir/deskewed-scan.png', 'mydir/original-scan.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'file in input folder');
  AssertEquals('file in input folder: dir', '', FCmdOptions.OutputDir);
  AssertEquals('file in input folder: file', 'mydir/deskewed-scan.png', FCmdOptions.OutputFileName);

  ParseResult := FCmdOptions.Parse(['-g', 'd', '-o', 'out.png', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'file in detect only');
  AssertEquals('file in detect only: work image', 'out.work.png', FCmdOptions.WorkImageFileName);

  // Output file name equal to the input: no deskewing in place, also when spelled differently
  ParseResult := FCmdOptions.Parse(['-o', 'scans/in.png', 'scans/in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Output file is the input file', 'same file');
  ParseResult := FCmdOptions.Parse(['-o', './scans/../scans/in.png', 'scans/in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Output file is the input file', 'same file, other spelling');
  ParseResult := FCmdOptions.Parse(['-o', 'in.png', CurrentDir + PathDelim + 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Output file is the input file', 'same file, relative and absolute');
{$IFDEF MSWINDOWS}
  // File names are not case sensitive on Windows
  ParseResult := FCmdOptions.Parse(['-o', 'SCANS/IN.PNG', 'scans/in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Output file is the input file', 'same file, other case');
{$ENDIF}
  // Detect only mode writes no image, the report is named after the file
  ParseResult := FCmdOptions.Parse(['-g', 'd', '-o', 'scans/in.png', 'scans/in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'same file in detect only');
  AssertEquals('same file in detect only: report', 'scans/in.png.json', FCmdOptions.JsonReportFileName);
end;

procedure TTestCmdLineOptions.TestParametersTextIgnoresLocale;
var
  OldDecimal, OldThousand: Char;
  Text: string;
begin
  // Parameter listing (-s p) must not depend on the system locale
  OldDecimal := SysUtils.FormatSettings.DecimalSeparator;
  OldThousand := SysUtils.FormatSettings.ThousandSeparator;
  try
    SysUtils.FormatSettings.DecimalSeparator := ',';
    SysUtils.FormatSettings.ThousandSeparator := '.';
    AssertParseSuccesAndEmptyError(FCmdOptions.Parse(['-a', '7.5', '-d', '0.25', '-l', '0.05',
      '-m', '1.5,2,%', 'in.png']), 'decimal comma locale');
    Text := FCmdOptions.OptionsToString;
    AssertTrue('max angle: ' + Text, Pos('max angle           = 7.5' + sLineBreak, Text) > 0);
    AssertTrue('angle step: ' + Text, Pos('angle step          = 0.25' + sLineBreak, Text) > 0);
    AssertTrue('skip angle: ' + Text, Pos('skip angle          = 0.05' + sLineBreak, Text) > 0);
    AssertTrue('margins: ' + Text, Pos('content margins     = 1.50,2.00,1.50,2.00 %', Text) > 0);
  finally
    SysUtils.FormatSettings.DecimalSeparator := OldDecimal;
    SysUtils.FormatSettings.ThousandSeparator := OldThousand;
  end;
end;

procedure TTestCmdLineOptions.TestParametersToJson;
var
  Text: string;

  function ParseToJson(const Args: array of string): string;
  var
    Json: TJsonWriter;
  begin
    AssertParseSuccesAndEmptyError(FCmdOptions.Parse(Args));
    Json := TJsonWriter.Create;
    try
      Json.BeginObject;
      FCmdOptions.WriteToJson(Json);
      Json.EndObject;
      Result := Json.GetText;
    finally
      Json.Free;
    end;
  end;

  procedure AssertHas(const Msg, Member: string);
  begin
    AssertTrue(Msg + ': ' + Member + ' in ' + Text, Pos(Member, Text) > 0);
  end;

begin
  Text := ParseToJson(['in.png']);
  AssertHas('defaults', '"maxAngle": 10,');
  AssertHas('defaults', '"angleStep": 0.1,');
  AssertHas('defaults', '"skipAngle": 0.01,');
  AssertHas('defaults', '"thresholding": "auto",');
  AssertHas('defaults', '"thresholdLevel": null,');
  AssertHas('defaults', '"contentArea": "page",');
  AssertHas('defaults', '"contentAreaValues": null,');
  AssertHas('defaults', '"contentAreaUnit": "px",');
  AssertHas('defaults', '"dpiOverride": null,');
  AssertHas('defaults', '"resamplingFilter": "linear",');
  AssertHas('defaults', '"backgroundColor": "FF000000",');
  AssertHas('defaults', '"outputFormat": null,');
  AssertHas('defaults', '"jpegQuality": null,');
  AssertHas('defaults', '"tiffCompression": null,');
  AssertHas('defaults', '"detectOnly": false,');
  AssertHas('defaults', '"forceRotation": false,');
  AssertHas('defaults', '"cropToInput": false,');
  AssertHas('defaults', '"saveWorkImage": false,');
  AssertHas('defaults', '"saveDebugOutput": false');

  Text := ParseToJson(['-a', '25.5', '-d', '0.05', '-l', '1', '-t', '100', '-m', '5,10,mm', '-p', '300',
    '-q', 'lanczos', '-b', '80ff0000', '-f', 'g8', '-c', 'j85,tdeflate', '-g', 'cdf', '-s', 'wh', 'in.png']);
  AssertHas('all set', '"maxAngle": 25.5,');
  AssertHas('all set', '"angleStep": 0.05,');
  AssertHas('all set', '"skipAngle": 1,');
  AssertHas('all set', '"thresholding": "explicit",');
  AssertHas('all set', '"thresholdLevel": 100,');
  AssertHas('all set', '"contentArea": "margins",');
  AssertHas('all set', '"contentAreaValues": [5, 10, 5, 10],');
  AssertHas('all set', '"contentAreaUnit": "mm",');
  AssertHas('all set', '"dpiOverride": 300,');
  AssertHas('all set', '"resamplingFilter": "lanczos",');
  AssertHas('all set', '"backgroundColor": "80FF0000",');
  AssertHas('all set', '"outputFormat": "Gray8",');
  AssertHas('all set', '"jpegQuality": 85,');
  AssertHas('all set', '"tiffCompression": "deflate",');
  AssertHas('all set', '"detectOnly": true,');
  AssertHas('all set', '"forceRotation": true,');
  AssertHas('all set', '"cropToInput": true,');
  AssertHas('all set', '"saveWorkImage": true,');
  AssertHas('all set', '"saveDebugOutput": true');

  Text := ParseToJson(['-r', '10,20,190.5,80,%', 'in.png']);
  AssertHas('rect', '"contentArea": "rect",');
  AssertHas('rect', '"contentAreaValues": [10, 20, 190.5, 80],');
  AssertHas('rect', '"contentAreaUnit": "%",');

  Text := ParseToJson(['-r', 'auto', 'in.png']);
  AssertHas('auto', '"contentArea": "auto",');
  AssertHas('auto', '"contentAreaValues": null,');
end;

procedure TTestCmdLineOptions.TestContentRect;
var
  ParseResult: Boolean;
begin
  ParseResult := FCmdOptions.Parse(['-r', '10,20,190,80', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, '4 values');
  AssertEquals('ContentRect', TSizeRect.Make(10, 20, 190, 80), FCmdOptions.ContentRect);
  AssertTrue('Unit: pixels (Default)', suPixels = FCmdOptions.ContentSizeUnit);

  ParseResult := FCmdOptions.Parse(['-r', '10', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid definition of content rectangle', '1 value');
  ParseResult := FCmdOptions.Parse(['-r', '1,1,1,1,1', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid definition of content rectangle', '5 values, no unit');
  ParseResult := FCmdOptions.Parse(['-r', '1,1,1,1,nm', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid definition of content rectangle', '5 values, bad unit');
  ParseResult := FCmdOptions.Parse(['-r', '1,1,%', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid definition of content rectangle', '3 values, unit');

  ParseResult := FCmdOptions.Parse(['-r', '0.1,0.2,19.0,8.5,%', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, '4 float values + unit');
  AssertEquals('ContentRect float + unit', TSizeRect.Make(0.1, 0.2, 19.0, 8.5), FCmdOptions.ContentRect);
  AssertTrue('Unit: Pct', suPercent = FCmdOptions.ContentSizeUnit);

  AssertTrue('Parse: cm', FCmdOptions.Parse(['-r', '0.13,0,190,80,cm', 'in.png']));
  AssertTrue('Unit: cm', suCm = FCmdOptions.ContentSizeUnit);
  AssertTrue('Parse: mm', FCmdOptions.Parse(['-r', '0,0,190,80,mm', 'in.png']));
  AssertTrue('Unit: mm', suMm = FCmdOptions.ContentSizeUnit);
  AssertTrue('Parse: inch', FCmdOptions.Parse(['-r', '0,0,190,80.731,in', 'in.png']));
  AssertTrue('Unit: inch', suInch = FCmdOptions.ContentSizeUnit);
  AssertTrue('Parse: pixels', FCmdOptions.Parse(['-r', '0,0,190,80,px', 'in.png']));
  AssertTrue('Unit: pixels', suPixels = FCmdOptions.ContentSizeUnit);

  ParseResult := FCmdOptions.Parse(['-m', '10', '-r', '10,10,100,100', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Cannot accept content rectangle when content margins are already defined', 'margins given');

  // Automatic content rectangle
  AssertFalse('Auto off after explicit rect', FCmdOptions.AutoContentRect);
  ParseResult := FCmdOptions.Parse(['-r', 'auto', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'auto');
  AssertTrue('Auto content rect', FCmdOptions.AutoContentRect);
  AssertTrue('No explicit rect with auto', FCmdOptions.ContentRect.IsNull);

  ParseResult := FCmdOptions.Parse(['-r', 'AUTO', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'auto upper case');
  AssertTrue('Auto content rect upper case', FCmdOptions.AutoContentRect);

  ParseResult := FCmdOptions.Parse(['-r', 'auto', '-r', '10,20,190,80', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'explicit rect after auto');
  AssertFalse('Explicit rect wins', FCmdOptions.AutoContentRect);
  AssertEquals('Explicit rect after auto', TSizeRect.Make(10, 20, 190, 80), FCmdOptions.ContentRect);

  ParseResult := FCmdOptions.Parse(['-r', 'automatic', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid definition of content rectangle', 'bad auto');
  ParseResult := FCmdOptions.Parse(['-m', '10', '-r', 'auto', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Cannot accept content rectangle when content margins are already defined', 'margins + auto');
end;

procedure TTestCmdLineOptions.TestNonFiniteNumbers;
const
  Values: array[0..4] of string = ('nan', 'NaN', 'inf', '-inf', '+inf');
var
  ParseResult: Boolean;
  V: string;
  I: Integer;
begin
  // TryStrToFloat accepts these: they must end as a parameter error, not as an exception
  // (comparing NaN in a range check raised EInvalidOp)
  for I := Low(Values) to High(Values) do
  begin
    V := Values[I];

    ParseResult := FCmdOptions.Parse(['-a', V, 'in.png']);
    AssertParseFailAndErrorContains(ParseResult, 'Invalid value for max angle parameter', '-a ' + V);
    ParseResult := FCmdOptions.Parse(['-d', V, 'in.png']);
    AssertParseFailAndErrorContains(ParseResult, 'Invalid value for angle step parameter', '-d ' + V);
    ParseResult := FCmdOptions.Parse(['-l', V, 'in.png']);
    AssertParseFailAndErrorContains(ParseResult, 'Invalid value for skip angle parameter', '-l ' + V);

    ParseResult := FCmdOptions.Parse(['-r', V + ',0,10,10', 'in.png']);
    AssertParseFailAndErrorContains(ParseResult, 'Invalid definition of content rectangle', '-r first ' + V);
    ParseResult := FCmdOptions.Parse(['-r', '0,0,10,' + V + ',px', 'in.png']);
    AssertParseFailAndErrorContains(ParseResult, 'Invalid definition of content rectangle', '-r last ' + V);

    ParseResult := FCmdOptions.Parse(['-m', V, 'in.png']);
    AssertParseFailAndErrorContains(ParseResult, 'Invalid definition of content margins', '-m ' + V);
    ParseResult := FCmdOptions.Parse(['-m', '10,' + V + ',mm', 'in.png']);
    AssertParseFailAndErrorContains(ParseResult, 'Invalid definition of content margins', '-m second ' + V);
    ParseResult := FCmdOptions.Parse(['-m', '1,2,3,' + V, 'in.png']);
    AssertParseFailAndErrorContains(ParseResult, 'Invalid definition of content margins', '-m fourth ' + V);
  end;
end;

procedure TTestCmdLineOptions.TestContentValueLimits;
var
  ParseResult: Boolean;
begin
  // From 0 to MaxSizeRectValue: positions of the edges and widths of margins
  ParseResult := FCmdOptions.Parse(['-r', '0,0,1000000,1000000', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'Largest rect');
  AssertEquals('Largest rect', TSizeRect.Make(0, 0, 1000000, 1000000), FCmdOptions.ContentRect);
  ParseResult := FCmdOptions.Parse(['-m', '1000000,mm', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, 'Largest margins');

  ParseResult := FCmdOptions.Parse(['-r', '-1,0,100,100', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid definition of content rectangle', 'Negative rect');
  ParseResult := FCmdOptions.Parse(['-r', '0,0,100,1000001', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid definition of content rectangle', 'Too large rect');
  ParseResult := FCmdOptions.Parse(['-r', '0,0,1e300,100', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid definition of content rectangle', 'Huge rect');
  ParseResult := FCmdOptions.Parse(['-m', '-5', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid definition of content margins', 'Negative margins');
  ParseResult := FCmdOptions.Parse(['-m', '10,2e6,%', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid definition of content margins', 'Too large margins');
end;

procedure TTestCmdLineOptions.TestContentMargins;
var
  ParseResult: Boolean;
begin
  ParseResult := FCmdOptions.Parse(['-m', '100,120,140,80', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, '4 values');
  AssertEquals('ContentMargins', TSizeRect.Make(100, 120, 140, 80), FCmdOptions.ContentMargins);
  AssertTrue('Unit: pixels (Default)', suPixels = FCmdOptions.ContentSizeUnit);

  ParseResult := FCmdOptions.Parse(['-m', '10,12,14,8,mm', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, '4 values + unit');
  AssertEquals('ContentMargins + unit', TSizeRect.Make(10, 12, 14, 8), FCmdOptions.ContentMargins);
  AssertTrue('Unit: mm', suMm = FCmdOptions.ContentSizeUnit);

  ParseResult := FCmdOptions.Parse(['-m', '100', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, '1 value');
  AssertEquals('ContentMargins 1 value', TSizeRect.Make(100, 100, 100, 100), FCmdOptions.ContentMargins);

  ParseResult := FCmdOptions.Parse(['-m', '15.5,%', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, '1 value + unit');
  AssertEquals('ContentMargins 1 value', TSizeRect.Make(15.5, 15.5, 15.5, 15.5), FCmdOptions.ContentMargins);
  AssertTrue('Unit: pct', suPercent = FCmdOptions.ContentSizeUnit);

  ParseResult := FCmdOptions.Parse(['-m', '100, 200', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, '2 values');
  AssertEquals('ContentMargins 2 values', TSizeRect.Make(100, 200, 100, 200), FCmdOptions.ContentMargins);

  ParseResult := FCmdOptions.Parse(['-m', '1,2,cm', 'in.png']);
  AssertParseSuccesAndEmptyError(ParseResult, '2 values + unit');
  AssertEquals('ContentMargins 2 values + unit', TSizeRect.Make(1, 2, 1, 2), FCmdOptions.ContentMargins);
  AssertTrue('Unit: cm', suCm = FCmdOptions.ContentSizeUnit);

  ParseResult := FCmdOptions.Parse(['-m', '1,1,1,1,1', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid definition of content margins', '5 values, no unit');
  ParseResult := FCmdOptions.Parse(['-m', '1,1,1', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid definition of content margins', '3 values, no unit');
  ParseResult := FCmdOptions.Parse(['-m', '1,1,xibalba', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid definition of content margins', '3 values, bad unit');
  ParseResult := FCmdOptions.Parse(['-m', 'mm,1,1', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid definition of content margins', 'unit first');
  ParseResult := FCmdOptions.Parse(['-m', '1,1,1,1,1,in', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Invalid definition of content margins', '6 values');

  ParseResult := FCmdOptions.Parse(['-r', '10,10,100,100', '-m', '10', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Cannot accept content margins when content rectangle is already defined', 'content rect given');
  ParseResult := FCmdOptions.Parse(['-r', 'auto', '-m', '10', 'in.png']);
  AssertParseFailAndErrorContains(ParseResult, 'Cannot accept content margins when content rectangle is already defined', 'auto content rect given');
end;

procedure TTestCmdLineOptions.TestCalcDetectionRect;
var
  FinalRect, ImageBounds: TRect;
  Metadata: TMetadata;
begin
  Metadata := TMetadata.Create;
  ImageBounds := Rect(0, 0, 500, 1000);

  AssertTrue(FCmdOptions.Parse(['in.png']));
  AssertTrue(FCmdOptions.CalcContentRectForImage(ImageBounds, Metadata, FinalRect));
  AssertEquals('No content reduction', ImageBounds, FinalRect);

  // Automatic content rect is searched for in the whole page
  AssertTrue(FCmdOptions.Parse(['-r', 'auto', 'in.png']));
  AssertTrue(FCmdOptions.CalcContentRectForImage(ImageBounds, Metadata, FinalRect));
  AssertEquals('Auto content rect', ImageBounds, FinalRect);

  // Page Margins
  AssertTrue(FCmdOptions.Parse(['-m', '100,120,140,80', 'in.png']));
  AssertTrue(FCmdOptions.CalcContentRectForImage(ImageBounds, Metadata, FinalRect));
  AssertEquals('M 4x px', Rect(100, 120, 360, 920), FinalRect);

  AssertTrue(FCmdOptions.Parse(['-m', '100', 'in.png']));
  AssertTrue(FCmdOptions.CalcContentRectForImage(ImageBounds, Metadata, FinalRect));
  AssertEquals('M 1x px', Rect(100, 100, 400, 900), FinalRect);

  AssertTrue(FCmdOptions.Parse(['-m', '10,%', 'in.png']));
  AssertTrue(FCmdOptions.CalcContentRectForImage(ImageBounds, Metadata, FinalRect));
  AssertEquals('M 1x %', Rect(50, 100, 450, 900), FinalRect);

  AssertTrue(FCmdOptions.Parse(['-m', '1,20,%', 'in.png']));
  AssertTrue(FCmdOptions.CalcContentRectForImage(ImageBounds, Metadata, FinalRect));
  AssertEquals('M 2x %', Rect(5, 200, 495, 800), FinalRect);

  // Page Rect
  AssertTrue(FCmdOptions.Parse(['-r', '100,120,440,800', 'in.png']));
  AssertTrue(FCmdOptions.CalcContentRectForImage(ImageBounds, Metadata, FinalRect));
  AssertEquals('R 4x px', Rect(100, 120, 440, 800), FinalRect);

  AssertTrue(FCmdOptions.Parse(['-r', '10,20,90,80,%', 'in.png']));
  AssertTrue(FCmdOptions.CalcContentRectForImage(ImageBounds, Metadata, FinalRect));
  AssertEquals('R 4x %', Rect(50, 200, 450, 800), FinalRect);

  // Failures
  AssertTrue(FCmdOptions.Parse(['-m', '1,in', 'in.png']));
  AssertFalse('Missing DPI', FCmdOptions.CalcContentRectForImage(ImageBounds, Metadata, FinalRect));

  // Negative values are refused by Parse already, a rect beyond the image is not
  AssertTrue(FCmdOptions.Parse(['-r', '600,1200,700,1300', 'in.png']));
  AssertFalse('Rect off the image', FCmdOptions.CalcContentRectForImage(ImageBounds, Metadata, FinalRect));

  AssertTrue(FCmdOptions.Parse(['-m', '50.1,%', 'in.png']));
  AssertFalse('Margins too big', FCmdOptions.CalcContentRectForImage(ImageBounds, Metadata, FinalRect));

  // With physical sizes
  Metadata.SetPhysicalPixelSize(TResolutionUnit.ruDpi, 50, 100);  // Img is 10x10 inches
  AssertTrue(FCmdOptions.Parse(['-m', '1,in', 'in.png']));
  AssertTrue(FCmdOptions.CalcContentRectForImage(ImageBounds, Metadata, FinalRect));
  AssertEquals('M 1x in', Rect(50, 100, 450, 900), FinalRect);

  Metadata.SetPhysicalPixelSize(TResolutionUnit.ruDpcm, 50, 100);  // Img is 10x10 cm
  AssertTrue(FCmdOptions.Parse(['-m', '1,cm', 'in.png']));
  AssertTrue(FCmdOptions.CalcContentRectForImage(ImageBounds, Metadata, FinalRect));
  AssertEquals('M 1x cm', Rect(50, 100, 450, 900), FinalRect);

  AssertTrue(FCmdOptions.Parse(['-m', '1,mm', 'in.png']));
  AssertTrue(FCmdOptions.CalcContentRectForImage(ImageBounds, Metadata, FinalRect));
  AssertEquals('M 1x mm', Rect(5, 10, 495, 990), FinalRect);

  Metadata.SetPhysicalPixelSize(TResolutionUnit.ruSizeInMicroMeters, 200, 100); // Img is 10x10 cm
  AssertTrue(FCmdOptions.Parse(['-m', '10,mm', 'in.png']));
  AssertTrue(FCmdOptions.CalcContentRectForImage(ImageBounds, Metadata, FinalRect));
  AssertEquals('M 1x mm', Rect(50, 100, 450, 900), FinalRect);

  Metadata.Free;
end;

initialization
  RegisterTest(TTestCmdLineOptions);
end.

