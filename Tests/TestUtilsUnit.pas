unit TestUtilsUnit;

interface

uses
  Types, Classes, SysUtils,
  DeskewTestUtils,
  ImagingTypes, Imaging, ImagingUtility,
  Utils;

type
  TTestUtils = class(TDeskewTestCase)
  published
    procedure TestIsRectNull;
    procedure TestSizeRectIsNull;
    procedure TestSizeRectTryParse;
    procedure TestTryStrToFiniteFloat;
    procedure TestRectToStr;
    procedure TestSizeRectToPixels;
    procedure TestSizeRectToPixelsPhysicalUnits;
    procedure TestSizeRectToPixelsWithoutDpi;
    procedure TestPathDelimiterAndDirectory;
    procedure TestEndsWithPathDelimiterPerPlatform;
    procedure TestEnsureOutputLocation;
    procedure TestImagingLibraries;
  end;

  TTestJsonWriter = class(TDeskewTestCase)
  published
    procedure TestQuote;
    procedure TestQuoteNonAscii;
    procedure TestFloat;
    procedure TestFloatIgnoresLocale;
    procedure TestEmptyObject;
    procedure TestArrays;
    procedure TestDocument;
  end;

implementation

uses
  Math;

{ TTestUtils }

procedure TTestUtils.TestIsRectNull;
begin
  AssertTrue('NullRect', IsRectNull(NullRect));
  AssertTrue('all zero', IsRectNull(Rect(0, 0, 0, 0)));
  AssertFalse('left', IsRectNull(Rect(1, 0, 0, 0)));
  AssertFalse('top', IsRectNull(Rect(0, 1, 0, 0)));
  AssertFalse('right', IsRectNull(Rect(0, 0, 1, 0)));
  AssertFalse('bottom', IsRectNull(Rect(0, 0, 0, 1)));
  AssertFalse('negative', IsRectNull(Rect(-1, 0, 0, 0)));
  // Empty is not the same as null
  AssertFalse('empty but not null', IsRectNull(Rect(10, 10, 10, 10)));
end;

procedure TTestUtils.TestSizeRectIsNull;
begin
  AssertTrue('all zero', TSizeRect.Make(0, 0, 0, 0).IsNull);
  AssertFalse('left', TSizeRect.Make(0.5, 0, 0, 0).IsNull);
  AssertFalse('top', TSizeRect.Make(0, 0.5, 0, 0).IsNull);
  AssertFalse('right', TSizeRect.Make(0, 0, 0.5, 0).IsNull);
  AssertFalse('bottom', TSizeRect.Make(0, 0, 0, 0.001).IsNull);
  AssertFalse('negative', TSizeRect.Make(0, 0, 0, -1).IsNull);
end;

procedure TTestUtils.TestSizeRectTryParse;
var
  R: TSizeRect;
begin
  AssertTrue('one value', TSizeRect.TryParse(['15.5'], R));
  AssertEquals('one value: all sides', TSizeRect.Make(15.5, 15.5, 15.5, 15.5), R);
  AssertTrue('two values', TSizeRect.TryParse(['10', '20'], R));
  AssertEquals('two values: horizontal, vertical', TSizeRect.Make(10, 20, 10, 20), R);
  AssertTrue('four values', TSizeRect.TryParse(['1', '2', '3', '4'], R));
  AssertEquals('four values', TSizeRect.Make(1, 2, 3, 4), R);
  AssertTrue('zero', TSizeRect.TryParse(['0'], R));
  AssertTrue('zero is null', R.IsNull);
  AssertTrue('largest', TSizeRect.TryParse([IntToStr(MaxSizeRectValue)], R));
  AssertEquals('largest value', TSizeRect.Make(MaxSizeRectValue, MaxSizeRectValue, MaxSizeRectValue, MaxSizeRectValue), R);
  // Decimal point whatever the locale is
  AssertTrue('decimal point', TSizeRect.TryParse(['0.25', '1e2'], R));
  AssertEquals('decimal point values', TSizeRect.Make(0.25, 100, 0.25, 100), R);

  AssertFalse('no values', TSizeRect.TryParse([], R));
  AssertFalse('three values', TSizeRect.TryParse(['1', '2', '3'], R));
  AssertFalse('five values', TSizeRect.TryParse(['1', '2', '3', '4', '5'], R));
  AssertFalse('not a number', TSizeRect.TryParse(['1', 'px'], R));
  AssertFalse('empty', TSizeRect.TryParse([''], R));
  AssertFalse('decimal comma', TSizeRect.TryParse(['1,5'], R));
  AssertFalse('negative', TSizeRect.TryParse(['1', '-0.5'], R));
  AssertFalse('too large', TSizeRect.TryParse(['1', '2', '3', '1000000.5'], R));
  AssertFalse('huge', TSizeRect.TryParse(['1e300'], R));
  AssertFalse('nan', TSizeRect.TryParse(['nan', '1'], R));
  AssertFalse('inf', TSizeRect.TryParse(['inf'], R));
  AssertTrue('failed parse leaves null rect', R.IsNull);
end;

procedure TTestUtils.TestTryStrToFiniteFloat;
var
  V: Double;
  FS: TFormatSettings;
begin
  FS := GetFormatSettingsForFloats;
  AssertTrue('number', TryStrToFiniteFloat('-2.5', V, FS));
  AssertEquals('number value', -2.5, V);
  AssertTrue('exponent', TryStrToFiniteFloat('1e300', V, FS));
  AssertFalse('nan', TryStrToFiniteFloat('nan', V, FS));
  AssertFalse('NaN', TryStrToFiniteFloat('NaN', V, FS));
  AssertFalse('inf', TryStrToFiniteFloat('inf', V, FS));
  AssertFalse('-inf', TryStrToFiniteFloat('-inf', V, FS));
  AssertFalse('not a number', TryStrToFiniteFloat('abc', V, FS));
end;

procedure TTestUtils.TestRectToStr;
begin
  AssertEquals('positive', '[10,20,300,400]', RectToStr(Rect(10, 20, 300, 400)));
  AssertEquals('null', '[0,0,0,0]', RectToStr(NullRect));
  AssertEquals('negative', '[-5,-1,0,7]', RectToStr(Rect(-5, -1, 0, 7)));
  AssertEquals('large', '[0,0,48000,44800]', RectToStr(Rect(0, 0, 48000, 44800)));
end;

procedure TTestUtils.TestSizeRectToPixels;
var
  Bounds: TRect;
  Metadata: TMetadata;
begin
  Bounds := Rect(0, 0, 500, 1000);
  Metadata := TMetadata.Create;
  try
    // Pixels are taken as they are, rounded
    AssertEquals('px', Rect(10, 20, 490, 980),
      TSizeRect.Make(10, 20, 490, 980).ToPixels(suPixels, Bounds, Metadata));
    // Round() takes halves to the even number: 489.5 -> 490
    AssertEquals('px rounded', Rect(10, 21, 490, 980),
      TSizeRect.Make(10.4, 20.6, 489.5, 980.2).ToPixels(suPixels, Bounds, Metadata));

    // Percents of the width for horizontal values, of the height for vertical ones
    AssertEquals('%', Rect(50, 200, 450, 800),
      TSizeRect.Make(10, 20, 90, 80).ToPixels(suPercent, Bounds, Metadata));
    AssertEquals('% whole', Bounds,
      TSizeRect.Make(0, 0, 100, 100).ToPixels(suPercent, Bounds, Metadata));
    AssertEquals('% fractions', Rect(3, 6, 497, 994),
      TSizeRect.Make(0.6, 0.6, 99.4, 99.4).ToPixels(suPercent, Bounds, Metadata));
  finally
    Metadata.Free;
  end;
end;

procedure TTestUtils.TestSizeRectToPixelsPhysicalUnits;
var
  Bounds: TRect;
  Metadata: TMetadata;
begin
  Bounds := Rect(0, 0, 2480, 3508);
  Metadata := TMetadata.Create;
  try
    // 254 DPI: 1 in = 254 px, 1 cm = 100 px, 1 mm = 10 px
    Metadata.SetPhysicalPixelSize(ruDpi, 254, 254);
    AssertEquals('mm', Rect(100, 200, 2400, 3400),
      TSizeRect.Make(10, 20, 240, 340).ToPixels(suMm, Bounds, Metadata));
    AssertEquals('cm', Rect(100, 250, 2400, 3400),
      TSizeRect.Make(1, 2.5, 24, 34).ToPixels(suCm, Bounds, Metadata));
    AssertEquals('in', Rect(254, 127, 2286, 3302),
      TSizeRect.Make(1, 0.5, 9, 13).ToPixels(suInch, Bounds, Metadata));

    // Different horizontal and vertical resolution
    Metadata.SetPhysicalPixelSize(ruDpi, 254, 127);
    AssertEquals('cm, X and Y DPI differ', Rect(100, 50, 200, 100),
      TSizeRect.Make(1, 1, 2, 2).ToPixels(suCm, Bounds, Metadata));
    AssertEquals('in, X and Y DPI differ', Rect(254, 127, 508, 254),
      TSizeRect.Make(1, 1, 2, 2).ToPixels(suInch, Bounds, Metadata));

    // Pixels and percents do not care about DPI
    AssertEquals('px with DPI', Rect(1, 2, 3, 4),
      TSizeRect.Make(1, 2, 3, 4).ToPixels(suPixels, Bounds, Metadata));
  finally
    Metadata.Free;
  end;
end;

procedure TTestUtils.TestSizeRectToPixelsWithoutDpi;
var
  Bounds: TRect;
  Metadata: TMetadata;
begin
  Bounds := Rect(0, 0, 500, 1000);
  Metadata := TMetadata.Create;
  try
    // Physical units need the resolution, null rect tells it is not known
    AssertTrue('mm', IsRectNull(TSizeRect.Make(10, 10, 20, 20).ToPixels(suMm, Bounds, Metadata)));
    AssertTrue('cm', IsRectNull(TSizeRect.Make(1, 1, 2, 2).ToPixels(suCm, Bounds, Metadata)));
    AssertTrue('in', IsRectNull(TSizeRect.Make(1, 1, 2, 2).ToPixels(suInch, Bounds, Metadata)));
    // These work without it
    AssertEquals('px', Rect(10, 10, 20, 20),
      TSizeRect.Make(10, 10, 20, 20).ToPixels(suPixels, Bounds, Metadata));
    AssertEquals('%', Rect(50, 100, 100, 200),
      TSizeRect.Make(10, 10, 20, 20).ToPixels(suPercent, Bounds, Metadata));
  finally
    Metadata.Free;
  end;
end;

procedure TTestUtils.TestPathDelimiterAndDirectory;
var
  CurrentDir: string;
begin
  AssertFalse('empty', EndsWithPathDelimiter(''));
  AssertTrue('slash', EndsWithPathDelimiter('reports/'));
  AssertTrue('path delimiter', EndsWithPathDelimiter('reports' + PathDelim));
  AssertFalse('file name', EndsWithPathDelimiter('reports/out.png'));

  AssertFalse('dir: empty', IsDirectoryName(''));
  AssertTrue('dir: trailing slash, does not exist', IsDirectoryName('no-such-dir-here/'));
  AssertFalse('dir: does not exist', IsDirectoryName('no-such-dir-here'));
  CurrentDir := ExcludeTrailingPathDelimiter(GetCurrentDir);
  AssertTrue('dir: existing', IsDirectoryName(CurrentDir));
end;

procedure TTestUtils.TestEnsureOutputLocation;
var
  Root, Dir: string;
begin
  // GetTempDir is FPC only, tests run in Bin/ anyway
  Root := IncludeTrailingPathDelimiter(GetCurrentDir) + 'deskew-test-' + IntToStr(GetTimeMicroseconds);
  Dir := Root + PathDelim + 'a' + PathDelim + 'b';
  try
    // All the missing directories are made, the file itself is not
    EnsureOutputLocation(Dir + PathDelim + 'out.png');
    AssertTrue('nested dirs', DirectoryExists(Dir));
    AssertFalse('no file', FileExists(Dir + PathDelim + 'out.png'));
    // Existing directories are fine, slash works as delimiter too
    EnsureOutputLocation(Root + '/a/b/out.png');
    AssertTrue('existing', DirectoryExists(Dir));
    // Bare file name goes to the current directory, nothing to make
    EnsureOutputLocation('out.png');
  finally
    RemoveDir(Dir);
    RemoveDir(Root + PathDelim + 'a');
    RemoveDir(Root);
  end;
  AssertFalse('cleaned up', DirectoryExists(Root));
end;

procedure TTestUtils.TestEndsWithPathDelimiterPerPlatform;
begin
  // Slash is a delimiter everywhere. On Linux and macOS it is also PathDelim,
  // the function used a set ['/', PathDelim] which did not even compile there
  // (duplicate set element). Running this test on those platforms covers it.
  AssertTrue('slash only', EndsWithPathDelimiter('/'));
  AssertTrue('PathDelim only', EndsWithPathDelimiter(PathDelim));
  AssertTrue('relative with slash', EndsWithPathDelimiter('a/b/'));
  AssertTrue('mixed, ends with slash', EndsWithPathDelimiter('a\b/'));
  AssertFalse('no delimiter at the end', EndsWithPathDelimiter('a/b'));
  AssertFalse('one character, no delimiter', EndsWithPathDelimiter('a'));
{$IFDEF MSWINDOWS}
  // Backslash is the Windows delimiter
  AssertTrue('backslash', EndsWithPathDelimiter('reports\'));
  AssertTrue('drive root', EndsWithPathDelimiter('C:\'));
{$ELSE}
  // Backslash is an ordinary character in file names here
  AssertFalse('backslash is not a delimiter', EndsWithPathDelimiter('reports\'));
{$ENDIF}
end;

procedure TTestUtils.TestImagingLibraries;
const
  Names: array[0..3] of string = ('zlib', 'JPEG', 'TIFF', 'WebP');
  // Allowed backends of each library, separated and enclosed by spaces
  Backends: array[0..3] of string = (
    ' bundled fpc delphi dynlib ', ' pascal turbojpeg ', ' pastiff libtiff ', ' pascal libwebp ');
var
  Libraries: TImagingLibraryInfos;
  I: Integer;
begin
  Libraries := GetImagingLibraries;
  AssertEquals('Number of libraries', Length(Names), Length(Libraries));
  for I := 0 to High(Libraries) do
  begin
    AssertEquals('Name', Names[I], Libraries[I].Name);
    // Pascal codecs are always there to fall back to, so "none" must not happen
    AssertTrue(Names[I] + ' backend: ' + Libraries[I].Backend,
      Pos(' ' + Libraries[I].Backend + ' ', Backends[I]) > 0);
    AssertTrue(Names[I] + ' description', Libraries[I].Description <> '');
    // Shared libraries tell their version (zlib has one for all backends)
    if (Libraries[I].Backend = 'dynlib') or (Libraries[I].Backend = 'libtiff') or
      (Libraries[I].Backend = 'libwebp') then
      AssertTrue(Names[I] + ' version', Libraries[I].Version <> '');
  end;
  AssertTrue('zlib version', Libraries[0].Version <> '');
  // The same answer when asked again
  AssertEquals('Asked again', Libraries[2].Backend, GetImagingLibraries[2].Backend);
end;

{ TTestJsonWriter }

procedure TTestJsonWriter.TestQuote;
begin
  AssertEquals('empty', '""', JsonQuote(''));
  AssertEquals('plain', '"deskew 1.35"', JsonQuote('deskew 1.35'));
  AssertEquals('quotes', '"say \"hi\""', JsonQuote('say "hi"'));
  AssertEquals('Windows path', '"C:\\Scans\\page 1.tif"', JsonQuote('C:\Scans\page 1.tif'));
  AssertEquals('Unix path', '"/home/me/page.tif"', JsonQuote('/home/me/page.tif'));
  AssertEquals('whitespace', '"a\tb\r\nc"', JsonQuote('a'#9'b'#13#10'c'));
  AssertEquals('control chars', '"\u0001\u001F\u007F"', JsonQuote(#1#31#127));
  AssertEquals('backspace, form feed', '"\b\f"', JsonQuote(#8#12));
end;

procedure TTestJsonWriter.TestQuoteNonAscii;
var
  S: UnicodeString;
begin
  // Built from the codes so the test does not depend on encoding of this file
  S := 'sken';
  S := S + WideChar($010D) + WideChar($00E9) + '.png';
  AssertEquals('Latin', '"sken\u010D\u00E9.png"', JsonQuote(S));

  S := WideChar($65E5);
  S := S + WideChar($672C);
  AssertEquals('CJK', '"\u65E5\u672C"', JsonQuote(S));

  // Characters outside of BMP are two escapes (surrogate pair)
  S := WideChar($D83D);
  S := S + WideChar($DE00);
  AssertEquals('surrogates', '"\uD83D\uDE00"', JsonQuote(S));
end;

procedure TTestJsonWriter.TestFloat;
begin
  AssertEquals('zero', '0', JsonFloat(0));
  AssertEquals('whole number', '10', JsonFloat(10));
  AssertEquals('one decimal', '0.1', JsonFloat(0.1));
  AssertEquals('negative', '-6.25', JsonFloat(-6.25));
  AssertEquals('default decimals', '0.333333', JsonFloat(1 / 3));
  AssertEquals('3 decimals', '0.984', JsonFloat(0.98371, 3));
  AssertEquals('rounded up', '1.5', JsonFloat(1.4996, 3));
  AssertEquals('no decimals', '77', JsonFloat(77.4, 0));
  AssertEquals('small one rounded to zero', '0', JsonFloat(0.0000001));
  AssertEquals('large', '2150400000', JsonFloat(2150400000.0));
  AssertEquals('NaN', 'null', JsonFloat(NaN));
  AssertEquals('infinity', 'null', JsonFloat(Infinity));
  AssertEquals('negative infinity', 'null', JsonFloat(NegInfinity));
end;

procedure TTestJsonWriter.TestFloatIgnoresLocale;
var
  OldDecimal, OldThousand: Char;
begin
  OldDecimal := SysUtils.FormatSettings.DecimalSeparator;
  OldThousand := SysUtils.FormatSettings.ThousandSeparator;
  try
    SysUtils.FormatSettings.DecimalSeparator := ',';
    SysUtils.FormatSettings.ThousandSeparator := '.';
    AssertEquals('decimal comma locale', '1234.5', JsonFloat(1234.5));
  finally
    SysUtils.FormatSettings.DecimalSeparator := OldDecimal;
    SysUtils.FormatSettings.ThousandSeparator := OldThousand;
  end;
end;

procedure TTestJsonWriter.TestEmptyObject;
var
  Json: TJsonWriter;
begin
  Json := TJsonWriter.Create;
  try
    Json.BeginObject;
    Json.EndObject;
    AssertEquals('empty root', '{}', Json.GetText);
  finally
    Json.Free;
  end;

  Json := TJsonWriter.Create;
  try
    Json.BeginObject;
    Json.BeginObject('inner');
    Json.EndObject;
    Json.EndObject;
    AssertEquals('empty inner', '{' + sLineBreak + '  "inner": {}' + sLineBreak + '}', Json.GetText);
  finally
    Json.Free;
  end;
end;

procedure TTestJsonWriter.TestArrays;
var
  Json: TJsonWriter;
begin
  Json := TJsonWriter.Create;
  try
    Json.BeginObject;
    Json.BeginArray('empty');
    Json.EndArray;
    Json.BeginArray('numbers');
    Json.AddInt('', 1);
    Json.AddFloat('', 2.5);
    Json.AddNull('');
    Json.EndArray;
    Json.BeginArray('objects');
    Json.BeginObject;
    Json.AddString('name', 'a');
    Json.EndObject;
    Json.BeginArray;
    Json.AddBool('', True);
    Json.EndArray;
    Json.EndArray;
    Json.EndObject;

    AssertEquals('arrays',
      '{' + sLineBreak +
      '  "empty": [],' + sLineBreak +
      '  "numbers": [' + sLineBreak +
      '    1,' + sLineBreak +
      '    2.5,' + sLineBreak +
      '    null' + sLineBreak +
      '  ],' + sLineBreak +
      '  "objects": [' + sLineBreak +
      '    {' + sLineBreak +
      '      "name": "a"' + sLineBreak +
      '    },' + sLineBreak +
      '    [' + sLineBreak +
      '      true' + sLineBreak +
      '    ]' + sLineBreak +
      '  ]' + sLineBreak +
      '}', Json.GetText);
  finally
    Json.Free;
  end;
end;

procedure TTestJsonWriter.TestDocument;
var
  Json: TJsonWriter;
  Expected: string;
begin
  Expected :=
    '{' + sLineBreak +
    '  "name": "page \"1\"",' + sLineBreak +
    '  "count": 3,' + sLineBreak +
    '  "big": 6451200000,' + sLineBreak +
    '  "detection": {' + sLineBreak +
    '    "skewAngle": -1.25,' + sLineBreak +
    '    "confidence": 0.5,' + sLineBreak +
    '    "reliable": true,' + sLineBreak +
    '    "contentRect": [10, 20, 300, 400],' + sLineBreak +
    '    "margins": [1.5, 2, 1.5, 2],' + sLineBreak +
    '    "stats": {' + sLineBreak +
    '      "rotated": false' + sLineBreak +
    '    }' + sLineBreak +
    '  },' + sLineBreak +
    '  "error": null' + sLineBreak +
    '}';

  Json := TJsonWriter.Create;
  try
    Json.BeginObject;
    Json.AddString('name', 'page "1"');
    Json.AddInt('count', 3);
    Json.AddInt('big', 6451200000);
    Json.BeginObject('detection');
    Json.AddFloat('skewAngle', -1.25);
    Json.AddFloat('confidence', 0.5004, 3);
    Json.AddBool('reliable', True);
    Json.AddRect('contentRect', Rect(10, 20, 300, 400));
    Json.AddFloatRect('margins', 1.5, 2, 1.5, 2);
    Json.BeginObject('stats');
    Json.AddBool('rotated', False);
    Json.EndObject;
    Json.EndObject;
    Json.AddNull('error');
    Json.EndObject;

    AssertEquals('document', Expected, Json.GetText);
  finally
    Json.Free;
  end;
end;

initialization
  RegisterTest(TTestUtils);
  RegisterTest(TTestJsonWriter);
end.
