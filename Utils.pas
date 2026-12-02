unit Utils;

interface

uses
  Types,
  SysUtils,
  Imaging,
  ImagingUtility;

const
  NullRect: TRect = (Left: 0; Top: 0; Right: 0; Bottom: 0);
  // Largest number accepted for a side of TSizeRect (a million pixels or a kilometer in mm)
  MaxSizeRectValue = 1000000;
  {$I BuildTarget.inc}

type
  TSizeUnit = (
    suPixels,
    suPercent,
    suMm,
    suCm,
    suInch
  );

  { Four sizes along the edges of the page in the units of TSizeUnit: the content
    rectangle of -r (positions of its edges from the top left corner of the image)
    or the margins of -m (widths of the parts left out at each edge). }
  TSizeRect = record
    Left, Top, Right, Bottom: Double;

    class function Make(ALeft, ATop, ARight, ABottom: Double): TSizeRect; static;
    // Parses 1 (all four), 2 (left and right, top and bottom) or 4 (left, top,
    //  right, bottom) numbers. Each must be a finite number from 0 to MaxSizeRectValue. }
    class function TryParse(const Values: array of string; out SizeRect: TSizeRect): Boolean; static;
    // True when all four are zero: nothing was given. Exact zero, do not use
    // for values that were calculated.
    function IsNull: Boolean;
    // Converts to pixels of the image: percents of its width and height, physical
    //  units with its resolution. Null rect when the unit needs a resolution that
    //  the metadata does not have. }
    function ToPixels(SizeUnit: TSizeUnit; const ImageBoundsPx: TRect; Metadata: TMetadata): TRect;
  end;

// Checks if all rect values are zero
function IsRectNull(const R: TRect): Boolean;
function RectToStr(const R: TRect): string;

{ Like TryStrToFloat but only for finite numbers: TryStrToFloat accepts "nan" and
  "inf" too, infinity makes no sense for any option and comparing NaN (in a range
  check) raises EInvalidOp because FPC unmasks the invalid operation exception. }
function TryStrToFiniteFloat(const S: string; out Value: Double;
  const FormatSettings: TFormatSettings): Boolean;

{ True when the path ends with a path delimiter. Slash counts on Windows too
  (Delphi's IncludeTrailingPathDelimiter does not know it there).}
function EndsWithPathDelimiter(const Path: string): Boolean;
{ True when the path names a directory: it ends with a path delimiter
  (does not have to exist then) or it is an existing directory.}
function IsDirectoryName(const Path: string): Boolean;
{ Creates the directories of the file name if they do not exist yet.}
procedure EnsureOutputLocation(const FileName: string);

type
  { Simple writer of JSON documents for the machine readable reports.
    Output is plain ASCII (other characters are escaped) so it is valid UTF-8
    and does not depend on the code page of the console or the system.
    Numbers do not depend on the system locale. }
  TJsonWriter = class
  private
    FText: string;
    // One item for each open object or array: True when it has some member already
    FHasMembers: array of Boolean;
    // One item for each open object or array: True for array (its items have no names)
    FIsArray: array of Boolean;
    procedure Open(const Name, Bracket: string; IsArray: Boolean);
    procedure Close(const Bracket: string);
    procedure WriteName(const Name: string);
    procedure AddRaw(const Name, RawValue: string);
  public
    constructor Create;

    // Root object is opened with an empty name. Items of arrays have empty names
    // (Add* methods and BeginObject/BeginArray inside an array).
    procedure BeginObject(const Name: string = '');
    procedure EndObject;
    // Every item of an array is written on its own line
    procedure BeginArray(const Name: string = '');
    procedure EndArray;

    procedure AddString(const Name, Value: string);
    procedure AddInt(const Name: string; const Value: Int64);
    // Value is rounded to the given number of decimal places.
    // Not a number and infinity are written as null.
    procedure AddFloat(const Name: string; const Value: Double; Decimals: Integer = 6);
    procedure AddBool(const Name: string; Value: Boolean);
    procedure AddNull(const Name: string);
    // Written as array [left, top, right, bottom]
    procedure AddRect(const Name: string; const R: TRect);
    procedure AddFloatRect(const Name: string; const Left, Top, Right, Bottom: Double);

    // Text of the document, all the objects must be closed already
    function GetText: string;
  end;

// Returns string as JSON string literal including the quotes.
function JsonQuote(const S: UnicodeString): string;
// Returns number as JSON number literal rounded to the given number of decimal places.
function JsonFloat(const Value: Double; Decimals: Integer = 6): string;

type
  { Third party library (codec) that Imaging uses for one kind of data. }
  TImagingLibraryInfo = record
    // zlib, JPEG, TIFF, WebP
    Name: string;
    // Implementation in use: bundled, fpc, delphi or dynlib (zlib), pascal or turbojpeg (JPEG),
    // pastiff or libtiff (TIFF), pascal or libwebp (WebP), none (not available)
    Backend: string;
    // Version of the library if it is known, empty otherwise
    Version: string;
    // The same for people, as Bench demo of Imaging shows it, e.g. 'libtiff 4.5.1 dynlib'
    Description: string;
  end;
  TImagingLibraryInfos = array of TImagingLibraryInfo;

{ Returns the libraries Imaging uses for zlib, JPEG, TIFF and WebP: shared libraries
  when they were found, Pascal codecs compiled in otherwise. Shared libraries are
  looked for when this is called for the first time (or when the first image needing
  them is loaded or saved), so this tells what the current run uses. }
function GetImagingLibraries: TImagingLibraryInfos;

implementation

uses
  Math,
  ImagingZLib,
  ImagingJpegLib,
  ImagingTiffBackend,
  ImagingLibWebP;

{ TSizeRect }

class function TSizeRect.Make(ALeft, ATop, ARight, ABottom: Double): TSizeRect;
begin
  Result.Left := ALeft;
  Result.Top := ATop;
  Result.Right := ARight;
  Result.Bottom := ABottom;
end;

class function TSizeRect.TryParse(const Values: array of string; out SizeRect: TSizeRect): Boolean;
var
  I: Integer;
  Numbers: array[0..3] of Double;
begin
  SizeRect := Make(0, 0, 0, 0);
  if not (Length(Values) in [1, 2, 4]) then
    Exit(False);

  for I := 0 to High(Values) do
    if not TryStrToFiniteFloat(Values[I], Numbers[I], GetFormatSettingsForFloats) or
       (Numbers[I] < 0) or (Numbers[I] > MaxSizeRectValue) then
      Exit(False);

  case Length(Values) of
    1: SizeRect := Make(Numbers[0], Numbers[0], Numbers[0], Numbers[0]);
    2: SizeRect := Make(Numbers[0], Numbers[1], Numbers[0], Numbers[1]);
    4: SizeRect := Make(Numbers[0], Numbers[1], Numbers[2], Numbers[3]);
  end;
  Result := True;
end;

function TSizeRect.IsNull: Boolean;
begin
  Result := (Left = 0) and (Top = 0) and (Right = 0) and (Bottom = 0);
end;

function TSizeRect.ToPixels(SizeUnit: TSizeUnit; const ImageBoundsPx: TRect; Metadata: TMetadata): TRect;

  function Scaled(WidthFactor, HeightFactor: Double): TRect;
  begin
    Result := Rect(Round(Left * WidthFactor),
                   Round(Top * HeightFactor),
                   Round(Right * WidthFactor),
                   Round(Bottom * HeightFactor));
  end;

var
  PixXSize, PixYSize: Double;
begin
  Assert(not IsRectEmpty(ImageBoundsPx) and not IsNull);
  Result := NullRect;

  case SizeUnit of
    suPixels:
      Result := Scaled(1, 1);
    suPercent:
      Result := Scaled(RectWidth(ImageBoundsPx) / 100, RectHeight(ImageBoundsPx) / 100);
    suMm:
      begin
        if not Metadata.GetPhysicalPixelSize(TResolutionUnit.ruDpcm, PixXSize, PixYSize) then
          Exit;
        Result := Scaled(PixXSize / 10, PixYSize / 10);
      end;
    suCm:
      begin
        if not Metadata.GetPhysicalPixelSize(TResolutionUnit.ruDpcm, PixXSize, PixYSize) then
          Exit;
        Result := Scaled(PixXSize, PixYSize);
      end;
    suInch:
      begin
        if not Metadata.GetPhysicalPixelSize(TResolutionUnit.ruDpi, PixXSize, PixYSize) then
          Exit;
        Result := Scaled(PixXSize, PixYSize);
      end;
    else
      Assert(False);
  end;
end;

function IsRectNull(const R: TRect): Boolean;
begin
  Result := (R.Left = 0) and (R.Top = 0) and (R.Right = 0) and (R.Bottom = 0);
end;

function RectToStr(const R: TRect): string;
begin
  Result := Format('[%d,%d,%d,%d]', [R.Left, R.Top, R.Right, R.Bottom]);
end;

function TryStrToFiniteFloat(const S: string; out Value: Double;
  const FormatSettings: TFormatSettings): Boolean;
begin
  Result := TryStrToFloat(S, Value, FormatSettings) and not IsNan(Value) and not IsInfinite(Value);
end;

function EndsWithPathDelimiter(const Path: string): Boolean;
begin
  Result := (Path <> '') and ((Path[Length(Path)] = '/') or (Path[Length(Path)] = PathDelim));
end;

function IsDirectoryName(const Path: string): Boolean;
begin
  Result := EndsWithPathDelimiter(Path) or ((Path <> '') and DirectoryExists(Path));
end;

procedure EnsureOutputLocation(const FileName: string);
var
  Dir, Path: string;
begin
  Path := ExpandFileName(FileName);
  Dir := GetFileDir(Path);
  if Dir <> '' then
    ForceDirectories(Dir);
end;

const
  SIndent = '  ';
  SNull = 'null';

function JsonQuote(const S: UnicodeString): string;
var
  I: Integer;
  C: WideChar;
begin
  Result := '"';
  for I := 1 to Length(S) do
  begin
    C := S[I];
    case Ord(C) of
      Ord('"'):  Result := Result + '\"';
      Ord('\'):  Result := Result + '\\';
      8:         Result := Result + '\b';
      9:         Result := Result + '\t';
      10:        Result := Result + '\n';
      12:        Result := Result + '\f';
      13:        Result := Result + '\r';
      32..33, 35..91, 93..126:
        Result := Result + Char(Ord(C));
    else
      // Control and non-ASCII characters (surrogate pairs as two escapes)
      Result := Result + '\u' + IntToHex(Ord(C), 4);
    end;
  end;
  Result := Result + '"';
end;

function JsonFloat(const Value: Double; Decimals: Integer): string;
var
  Scale, Rounded: Double;
begin
  if IsNan(Value) or IsInfinite(Value) then
    Exit(SNull);

  Scale := IntPower(10, Decimals);
  Rounded := Value;
  // Leave huge numbers as they are, they have no decimal places to round anyway
  if Abs(Value) < 1E15 / Scale then
    Rounded := Round(Value * Scale) / Scale;

  Result := FloatToStrF(Rounded, ffGeneral, 15, 0, GetFormatSettingsForFloats);
end;

// Strings in FPC are in the system code page (UTF-8 outside of Windows),
// in Delphi they are in Unicode already.
function ToUnicode(const S: string): UnicodeString;
begin
{$IF Defined(FPC) and not Defined(MSWINDOWS)}
  Result := UTF8Decode(S);
{$ELSE}
  Result := UnicodeString(S);
{$IFEND}
end;

{ TJsonWriter }

constructor TJsonWriter.Create;
begin
  FText := '';
  SetLength(FHasMembers, 0);
  SetLength(FIsArray, 0);
end;

procedure TJsonWriter.WriteName(const Name: string);
var
  I, Level: Integer;
begin
  Level := Length(FHasMembers);
  if Level = 0 then
  begin
    // Root value has no name
    Assert((Name = '') and (FText = ''));
    Exit;
  end;

  // Members of objects have names, items of arrays do not
  Assert((Name <> '') <> FIsArray[Level - 1]);
  if FHasMembers[Level - 1] then
    FText := FText + ',';
  FHasMembers[Level - 1] := True;

  FText := FText + sLineBreak;
  for I := 1 to Level do
    FText := FText + SIndent;
  if Name <> '' then
    FText := FText + JsonQuote(ToUnicode(Name)) + ': ';
end;

procedure TJsonWriter.AddRaw(const Name, RawValue: string);
begin
  WriteName(Name);
  FText := FText + RawValue;
end;

procedure TJsonWriter.Open(const Name, Bracket: string; IsArray: Boolean);
begin
  WriteName(Name);
  FText := FText + Bracket;
  SetLength(FHasMembers, Length(FHasMembers) + 1);
  FHasMembers[High(FHasMembers)] := False;
  SetLength(FIsArray, Length(FIsArray) + 1);
  FIsArray[High(FIsArray)] := IsArray;
end;

procedure TJsonWriter.Close(const Bracket: string);
var
  I, Level: Integer;
begin
  Level := Length(FHasMembers);
  Assert(Level > 0);

  if FHasMembers[Level - 1] then
  begin
    FText := FText + sLineBreak;
    for I := 1 to Level - 1 do
      FText := FText + SIndent;
  end;
  FText := FText + Bracket;
  SetLength(FHasMembers, Level - 1);
  SetLength(FIsArray, Level - 1);
end;

procedure TJsonWriter.BeginObject(const Name: string);
begin
  Open(Name, '{', False);
end;

procedure TJsonWriter.EndObject;
begin
  Assert(not FIsArray[High(FIsArray)]);
  Close('}');
end;

procedure TJsonWriter.BeginArray(const Name: string);
begin
  Open(Name, '[', True);
end;

procedure TJsonWriter.EndArray;
begin
  Assert(FIsArray[High(FIsArray)]);
  Close(']');
end;

procedure TJsonWriter.AddString(const Name, Value: string);
begin
  AddRaw(Name, JsonQuote(ToUnicode(Value)));
end;

procedure TJsonWriter.AddInt(const Name: string; const Value: Int64);
begin
  AddRaw(Name, IntToStr(Value));
end;

procedure TJsonWriter.AddFloat(const Name: string; const Value: Double; Decimals: Integer);
begin
  AddRaw(Name, JsonFloat(Value, Decimals));
end;

procedure TJsonWriter.AddBool(const Name: string; Value: Boolean);
begin
  if Value then
    AddRaw(Name, 'true')
  else
    AddRaw(Name, 'false');
end;

procedure TJsonWriter.AddNull(const Name: string);
begin
  AddRaw(Name, SNull);
end;

procedure TJsonWriter.AddRect(const Name: string; const R: TRect);
begin
  AddRaw(Name, Format('[%d, %d, %d, %d]', [R.Left, R.Top, R.Right, R.Bottom]));
end;

procedure TJsonWriter.AddFloatRect(const Name: string; const Left, Top, Right, Bottom: Double);
begin
  AddRaw(Name, '[' + JsonFloat(Left) + ', ' + JsonFloat(Top) + ', ' +
    JsonFloat(Right) + ', ' + JsonFloat(Bottom) + ']');
end;

function TJsonWriter.GetText: string;
begin
  Assert(Length(FHasMembers) = 0);
  Result := FText;
end;

function GetImagingLibraries: TImagingLibraryInfos;
const
  SZLibBackends: array[TZLibBackend] of string = ('bundled', 'fpc', 'delphi', 'dynlib');
  SZLibDescriptions: array[TZLibBackend] of string = ('bundled', 'FPC paszlib', 'Delphi RTL', 'dynlib');

  procedure Add(const Name, Backend, Version, Description: string);
  var
    I: Integer;
  begin
    I := Length(Result);
    SetLength(Result, I + 1);
    Result[I].Name := Name;
    Result[I].Backend := Backend;
    Result[I].Version := Version;
    Result[I].Description := Description;
  end;

var
  Version: string;
begin
  SetLength(Result, 0);

  Version := GetZLibVersion;
  Add('zlib', SZLibBackends[ZLibBackend], Version, SZLibDescriptions[ZLibBackend] + ' ' + Version);

  if JpegBackend = jbTurboJpeg then
    Add('JPEG', 'turbojpeg', '', 'TurboJPEG dynlib')
  else
    Add('JPEG', 'pascal', '', 'Pascal');

  case TiffBackend of
    tbPasTiff:
      Add('TIFF', 'pastiff', '', 'PasTiff');
    tbLibTiff:
      begin
        Version := TiffBackendVersion;
        Add('TIFF', 'libtiff', Version, 'libtiff ' + Version + ' dynlib');
      end;
  else
    Add('TIFF', 'none', '', 'none');
  end;

  case WebPBackend of
    wbPascal:
      Add('WebP', 'pascal', '', 'Pascal (load only)');
    wbLibWebP:
      begin
        Version := WebPBackendVersion;
        Add('WebP', 'libwebp', Version, 'libwebp ' + Version + ' dynlib');
      end;
  else
    Add('WebP', 'none', '', 'none');
  end;
end;

end.
