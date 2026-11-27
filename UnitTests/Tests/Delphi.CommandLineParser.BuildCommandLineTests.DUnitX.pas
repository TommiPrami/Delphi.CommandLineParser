unit Delphi.CommandLineParser.BuildCommandLineTests.DUnitX;

interface

uses
  System.DateUtils, System.SysUtils, DUnitX.TestFramework, Delphi.CommandLineParser;

type
  TBuildColor = (bcRed, bcGreen, bcBlue);

  TBuildOptions = class
  strict private
    FAt: TTime;
    FBig: Int64;
    FCache: Boolean;
    FColor: TBuildColor;
    FCount: Integer;
    FDay: TDate;
    FExtra: string;
    FInput: string;
    FName: string;
    FOutput: string;
    FRatio: Double;
    FStamp: TDateTime;
    FTags: TArray<string>;
    FVerbose: Boolean;
  public
    [CLPName('v'), CLPLongName('Verbose'), CLPDescription('Verbose')]
    property Verbose: Boolean read FVerbose write FVerbose;
    [CLPLongName('Cache'), CLPDefault('True'), CLPDescription('Cache')]
    property Cache: Boolean read FCache write FCache;
    [CLPLongName('Name'), CLPDescription('Name', '<string>')]
    property Name: string read FName write FName;
    [CLPLongName('Count'), CLPDefault('10'), CLPDescription('Count', '<int>')]
    property Count: Integer read FCount write FCount;
    [CLPLongName('Big'), CLPDescription('Big', '<int64>')]
    property Big: Int64 read FBig write FBig;
    [CLPLongName('Ratio'), CLPDescription('Ratio', '<float>')]
    property Ratio: Double read FRatio write FRatio;
    [CLPLongName('Day'), CLPDescription('Day', '<date>')]
    property Day: TDate read FDay write FDay;
    [CLPLongName('At'), CLPDescription('At', '<time>')]
    property At: TTime read FAt write FAt;
    [CLPLongName('Stamp'), CLPDescription('Stamp', '<datetime>')]
    property Stamp: TDateTime read FStamp write FStamp;
    [CLPLongName('Color'), CLPDefault('bcGreen'), CLPDescription('Color', '<color>')]
    property Color: TBuildColor read FColor write FColor;
    [CLPLongName('Tags'), CLPDescription('Tags', '<list>')]
    property Tags: TArray<string> read FTags write FTags;
    [CLPPosition(1), CLPDefault('in.txt'), CLPDescription('Input', '<file>')]
    property Input: string read FInput write FInput;
    [CLPPosition(2), CLPDescription('Output', '<file>')]
    property Output: string read FOutput write FOutput;
    [CLPPositionRest, CLPDescription('Extra', '<files>')]
    property Extra: string read FExtra write FExtra;
  end;

  TRequiredBuildOptions = class
  strict private
    FMode: string;
  public
    [CLPLongName('Mode'), CLPRequired, CLPDefault('fast'), CLPDescription('Mode', '<mode>')]
    property Mode: string read FMode write FMode;
  end;

  TEnvironmentBuildOptions = class
  strict private
    FLevel: Integer;
  public
    [CLPLongName('Level'), CLPEnvironment('CLP_BUILD_TEST_LEVEL'), CLPDescription('Level', '<int>')]
    property Level: Integer read FLevel write FLevel;
  end;

  TRangeBuildOptions = class
  strict private
    FN: Integer;
  public
    [CLPLongName('N'), CLPRange(1, 5), CLPDefault('1'), CLPDescription('N', '<int>')]
    property N: Integer read FN write FN;
  end;

  TBuildState = (bsUninitialized, bsOn, bsOff);

  TIllegalBuildOptions = class
  strict private
    FState: TBuildState;
  public
    [CLPLongName('State'), CLPIllegalValue('bsUninitialized'), CLPDefault('bsOn'), CLPDescription('State', '<state>')]
    property State: TBuildState read FState write FState;
  end;

  TExtendableBuildOptions = class
  strict private
    FDefine: Boolean;
  public
    [CLPLongName('Define'), CLPExtendable, CLPDefault('True'), CLPDescription('Define')]
    property Define: Boolean read FDefine write FDefine;
  end;

  TExtendableNoDefaultOptions = class
  strict private
    FDefine: Boolean;
  public
    [CLPLongName('Define'), CLPExtendable, CLPDescription('Define')]
    property Define: Boolean read FDefine write FDefine;
  end;

  [TestFixture]
  TBuildCommandLineTests = class(TObject)
  strict private
    function DefaultsObject: TBuildOptions;
    procedure FillAll(const AOpts: TBuildOptions);
    procedure AssertSameValues(const AExpected, AActual: TBuildOptions);
    procedure AssertBuildRaises(const AOpts: TObject);
  public
    [Test] procedure DefaultsGiveEmptyCommandLine;
    [Test] procedure BooleanTrueWrittenWithValueByDefault;
    [Test] procedure BooleanTrueWrittenBareWhenRequested;
    [Test] procedure BooleanFalseAgainstTrueDefaultAlwaysHasValue;
    [Test] procedure EqualsSeparator;
    [Test] procedure InvalidSeparatorRaises;
    [Test] procedure ValueWithSpaceIsQuotedOnlyInCommandLine;
    [Test] procedure FloatWrittenInShortestForm;
    [Test] procedure RoundTripAllTypes;
    [Test] procedure RequiredSwitchAlwaysWritten;
    [Test] procedure EnvironmentSwitchAlwaysWritten;
    [Test] procedure EarlierPositionalWrittenForLaterOne;
    [Test] procedure BuildDoesNotModifyObject;
    [Test] procedure ExtendableBooleanTrueWrittenBare;
    [Test] procedure QuoteInValueRaises;
    [Test] procedure ControlCharacterInValueRaises;
    [Test] procedure PositionalLookingLikeSwitchRaises;
    [Test] procedure PositionalLookingLikeResponseFileRaises;
    [Test] procedure EmptyPositionalThatMustBeWrittenRaises;
    [Test] procedure ValueOutsideRangeRaises;
    [Test] procedure IllegalEnumValueRaises;
    [Test] procedure ListElementWithSeparatorRaises;
    [Test] procedure ExtendableBooleanFalseRaises;
  end;

implementation

function TBuildCommandLineTests.DefaultsObject: TBuildOptions;
begin
  Result := TBuildOptions.Create;
  CreateCommandLineParser.Parse('', Result);
end;

procedure TBuildCommandLineTests.FillAll(const AOpts: TBuildOptions);
begin
  AOpts.Verbose := True;
  AOpts.Cache := False;
  AOpts.Name := 'hello world';
  AOpts.Count := 42;
  AOpts.Big := 5000000000;
  AOpts.Ratio := 0.1;
  AOpts.Day := EncodeDate(2026, 11, 27);
  AOpts.At := EncodeTime(13, 45, 30, 250);
  AOpts.Stamp := EncodeDateTime(2026, 11, 27, 13, 45, 30, 123);
  AOpts.Color := bcBlue;
  AOpts.Tags := ['a', 'b c'];
  AOpts.Input := 'in.txt'; // equals its default, but Output follows it
  AOpts.Output := 'out file.txt';
  AOpts.Extra := 'x'#13'y z';
end;

procedure TBuildCommandLineTests.AssertSameValues(const AExpected, AActual: TBuildOptions);
begin
  Assert.AreEqual(AExpected.Verbose, AActual.Verbose, 'Verbose');
  Assert.AreEqual(AExpected.Cache, AActual.Cache, 'Cache');
  Assert.AreEqual(AExpected.Name, AActual.Name, 'Name');
  Assert.AreEqual(AExpected.Count, AActual.Count, 'Count');
  Assert.AreEqual(AExpected.Big, AActual.Big, 'Big');
  Assert.IsTrue(AExpected.Ratio = AActual.Ratio, 'Ratio');
  Assert.IsTrue(SameDate(AExpected.Day, AActual.Day), 'Day');
  Assert.IsTrue(SameTime(AExpected.At, AActual.At), 'At');
  Assert.IsTrue(SameDateTime(AExpected.Stamp, AActual.Stamp), 'Stamp');
  Assert.AreEqual(Ord(AExpected.Color), Ord(AActual.Color), 'Color');
  Assert.AreEqual(string.Join('|', AExpected.Tags), string.Join('|', AActual.Tags), 'Tags');
  Assert.AreEqual(AExpected.Input, AActual.Input, 'Input');
  Assert.AreEqual(AExpected.Output, AActual.Output, 'Output');
  Assert.AreEqual(AExpected.Extra, AActual.Extra, 'Extra');
end;

procedure TBuildCommandLineTests.AssertBuildRaises(const AOpts: TObject);
begin
  try
    Assert.WillRaise(
      procedure
      begin
        CreateCommandLineParser.BuildCommandLine(AOpts);
      end,
      ECLPBuildError);
  finally
    AOpts.Free;
  end;
end;

procedure TBuildCommandLineTests.DefaultsGiveEmptyCommandLine;
begin
  var LOpts := DefaultsObject;
  try
    Assert.AreEqual('', CreateCommandLineParser.BuildCommandLine(LOpts));
  finally
    LOpts.Free;
  end;
end;

procedure TBuildCommandLineTests.BooleanTrueWrittenWithValueByDefault;
begin
  var LOpts := DefaultsObject;
  try
    LOpts.Verbose := True;
    Assert.AreEqual('-Verbose:True', CreateCommandLineParser.BuildCommandLine(LOpts));
  finally
    LOpts.Free;
  end;
end;

procedure TBuildCommandLineTests.BooleanTrueWrittenBareWhenRequested;
begin
  var LOpts := DefaultsObject;
  try
    LOpts.Verbose := True;
    Assert.AreEqual('-Verbose', CreateCommandLineParser.BuildCommandLine(LOpts, False));
  finally
    LOpts.Free;
  end;
end;

procedure TBuildCommandLineTests.BooleanFalseAgainstTrueDefaultAlwaysHasValue;
begin
  var LOpts := DefaultsObject;
  try
    LOpts.Cache := False;
    Assert.AreEqual('-Cache:False', CreateCommandLineParser.BuildCommandLine(LOpts, False));
  finally
    LOpts.Free;
  end;
end;

procedure TBuildCommandLineTests.EqualsSeparator;
begin
  var LOpts := DefaultsObject;
  try
    LOpts.Verbose := True;
    LOpts.Count := 7;
    Assert.AreEqual('-Verbose=True -Count=7', CreateCommandLineParser.BuildCommandLine(LOpts, True, '='));
  finally
    LOpts.Free;
  end;
end;

procedure TBuildCommandLineTests.InvalidSeparatorRaises;
begin
  var LOpts := DefaultsObject;
  try
    Assert.WillRaise(
      procedure
      begin
        CreateCommandLineParser.BuildCommandLine(LOpts, True, '#');
      end,
      ECLPBuildError);
  finally
    LOpts.Free;
  end;
end;

procedure TBuildCommandLineTests.ValueWithSpaceIsQuotedOnlyInCommandLine;
begin
  var LOpts := DefaultsObject;
  try
    LOpts.Name := 'a b';
    Assert.AreEqual('"-Name:a b"', CreateCommandLineParser.BuildCommandLine(LOpts));

    var LArgs := CreateCommandLineParser.BuildCommandLineArgs(LOpts);
    Assert.AreEqual(1, Length(LArgs));
    Assert.AreEqual('-Name:a b', LArgs[0]);
  finally
    LOpts.Free;
  end;
end;

procedure TBuildCommandLineTests.FloatWrittenInShortestForm;
begin
  var LOpts := DefaultsObject;
  try
    LOpts.Ratio := 0.1;
    Assert.AreEqual('-Ratio:0.1', CreateCommandLineParser.BuildCommandLine(LOpts));
  finally
    LOpts.Free;
  end;
end;

procedure TBuildCommandLineTests.RoundTripAllTypes;
begin
  var LSource := TBuildOptions.Create;
  try
    FillAll(LSource);

    for var LAddValue in [False, True] do
      for var LSeparator in [':', '='] do
      begin
        var LCommandLine := CreateCommandLineParser.BuildCommandLine(LSource, LAddValue, LSeparator);
        var LTarget := TBuildOptions.Create;
        try
          var LParser := CreateCommandLineParser;
          Assert.IsTrue(LParser.Parse(LCommandLine, LTarget), LParser.ErrorInfo.Text + ' in: ' + LCommandLine);
          AssertSameValues(LSource, LTarget);
        finally
          LTarget.Free;
        end;
      end;
  finally
    LSource.Free;
  end;
end;

procedure TBuildCommandLineTests.RequiredSwitchAlwaysWritten;
begin
  var LOpts := TRequiredBuildOptions.Create;
  try
    LOpts.Mode := 'fast'; // equals the default, still written
    Assert.AreEqual('-Mode:fast', CreateCommandLineParser.BuildCommandLine(LOpts));
  finally
    LOpts.Free;
  end;
end;

procedure TBuildCommandLineTests.EnvironmentSwitchAlwaysWritten;
begin
  var LOpts := TEnvironmentBuildOptions.Create;
  try
    // 0 is the zero value, but the receiving side might have the variable set.
    Assert.AreEqual('-Level:0', CreateCommandLineParser.BuildCommandLine(LOpts));
  finally
    LOpts.Free;
  end;
end;

procedure TBuildCommandLineTests.EarlierPositionalWrittenForLaterOne;
begin
  var LOpts := DefaultsObject;
  try
    LOpts.Output := 'o.txt';
    Assert.AreEqual('in.txt o.txt', CreateCommandLineParser.BuildCommandLine(LOpts));
  finally
    LOpts.Free;
  end;
end;

procedure TBuildCommandLineTests.BuildDoesNotModifyObject;
begin
  // Not parsed first: Count is 0, not its CLPDefault 10. Build must neither
  // apply the defaults to the object nor hide that 0 differs from 10.
  var LOpts := TBuildOptions.Create;
  try
    LOpts.Input := 'in.txt'; // an empty Input could not be written (see EmptyPositionalThatMustBeWrittenRaises)

    var LArgs := CreateCommandLineParser.BuildCommandLineArgs(LOpts);
    Assert.AreEqual(0, LOpts.Count);
    Assert.AreEqual(bcRed, LOpts.Color);
    Assert.Contains<string>(LArgs, '-Count:0');
    Assert.Contains<string>(LArgs, '-Cache:False');
    Assert.Contains<string>(LArgs, '-Color:bcRed');
  finally
    LOpts.Free;
  end;
end;

procedure TBuildCommandLineTests.ExtendableBooleanTrueWrittenBare;
begin
  // A value after an extendable Boolean's name would be read as its extension,
  // so it is written bare even when values are requested for Booleans.
  var LOpts := TExtendableNoDefaultOptions.Create;
  try
    LOpts.Define := True;
    Assert.AreEqual('-Define', CreateCommandLineParser.BuildCommandLine(LOpts, True));
  finally
    LOpts.Free;
  end;
end;

procedure TBuildCommandLineTests.QuoteInValueRaises;
begin
  var LOpts := DefaultsObject;
  LOpts.Name := 'say "hi"';
  AssertBuildRaises(LOpts);
end;

procedure TBuildCommandLineTests.ControlCharacterInValueRaises;
begin
  var LOpts := DefaultsObject;
  LOpts.Name := 'a'#9'b';
  AssertBuildRaises(LOpts);
end;

procedure TBuildCommandLineTests.PositionalLookingLikeSwitchRaises;
begin
  var LOpts := DefaultsObject;
  LOpts.Output := '-x';
  AssertBuildRaises(LOpts);
end;

procedure TBuildCommandLineTests.PositionalLookingLikeResponseFileRaises;
begin
  var LOpts := DefaultsObject;
  LOpts.Output := '@list.txt';
  AssertBuildRaises(LOpts);
end;

procedure TBuildCommandLineTests.EmptyPositionalThatMustBeWrittenRaises;
begin
  var LOpts := DefaultsObject;
  LOpts.Input := '';      // differs from its default 'in.txt' ...
  LOpts.Output := 'o.txt'; // ... and must hold position 1 anyway
  AssertBuildRaises(LOpts);
end;

procedure TBuildCommandLineTests.ValueOutsideRangeRaises;
begin
  var LOpts := TRangeBuildOptions.Create;
  LOpts.N := 9;
  AssertBuildRaises(LOpts);
end;

procedure TBuildCommandLineTests.IllegalEnumValueRaises;
begin
  var LOpts := TIllegalBuildOptions.Create; // State is bsUninitialized
  AssertBuildRaises(LOpts);
end;

procedure TBuildCommandLineTests.ListElementWithSeparatorRaises;
begin
  var LOpts := DefaultsObject;
  LOpts.Tags := ['a;b'];
  AssertBuildRaises(LOpts);
end;

procedure TBuildCommandLineTests.ExtendableBooleanFalseRaises;
begin
  var LOpts := TExtendableBuildOptions.Create;
  LOpts.Define := False; // differs from default True, but cannot be written
  AssertBuildRaises(LOpts);
end;

end.
