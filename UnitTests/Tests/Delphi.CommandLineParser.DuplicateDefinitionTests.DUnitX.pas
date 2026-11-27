unit Delphi.CommandLineParser.DuplicateDefinitionTests.DUnitX;

interface

uses
  System.SysUtils, DUnitX.TestFramework, Delphi.CommandLineParser;

type
  TDuplicateShortName = class
  strict private
    FAlpha: string;
    FBeta: string;
  public
    [CLPName('x'), CLPDescription('Alpha', '<string>')]
    property Alpha: string read FAlpha write FAlpha;
    [CLPName('x'), CLPDescription('Beta', '<string>')]
    property Beta: string read FBeta write FBeta;
  end;

  // Short name 'ver' declared BEFORE the switch whose abbreviation covers it.
  TAbbreviationAfterName = class
  strict private
    FVersion: string;
    FVerbose: Boolean;
  public
    [CLPName('ver'), CLPDescription('Version', '<string>')]
    property Version: string read FVersion write FVersion;
    [CLPLongName('Verbose', 'v'), CLPDescription('Verbose')]
    property Verbose: Boolean read FVerbose write FVerbose;
  end;

  // Same as above, declared in the opposite order.
  TAbbreviationBeforeName = class
  strict private
    FVersion: string;
    FVerbose: Boolean;
  public
    [CLPLongName('Verbose', 'v'), CLPDescription('Verbose')]
    property Verbose: Boolean read FVerbose write FVerbose;
    [CLPName('ver'), CLPDescription('Version', '<string>')]
    property Version: string read FVersion write FVersion;
  end;

  // Short name equal to the switch's own abbreviation: not a conflict.
  TOwnNameOverlap = class
  strict private
    FAutoTest: Boolean;
  public
    [CLPName('a'), CLPLongName('AutoTest', 'a'), CLPDescription('Auto test')]
    property AutoTest: Boolean read FAutoTest write FAutoTest;
  end;

  TDuplicatePosition = class
  strict private
    FFirst: string;
    FSecond: string;
  public
    [CLPPosition(1), CLPDescription('First', '<string>')]
    property First: string read FFirst write FFirst;
    [CLPPosition(1), CLPDescription('Second', '<string>')]
    property Second: string read FSecond write FSecond;
  end;

  // Valid: position 1 required, position 2 optional - only declared in reverse.
  TRequiredFirstDeclaredLast = class
  strict private
    FFirst: string;
    FSecond: string;
  public
    [CLPPosition(2), CLPDescription('Second', '<string>')]
    property Second: string read FSecond write FSecond;
    [CLPPosition(1), CLPRequired, CLPDescription('First', '<string>')]
    property First: string read FFirst write FFirst;
  end;

  // Invalid: position 1 optional, position 2 required - declared in reverse.
  TRequiredSecondDeclaredFirst = class
  strict private
    FFirst: string;
    FSecond: string;
  public
    [CLPPosition(2), CLPRequired, CLPDescription('Second', '<string>')]
    property Second: string read FSecond write FSecond;
    [CLPPosition(1), CLPDescription('First', '<string>')]
    property First: string read FFirst write FFirst;
  end;

  [TestFixture]
  TDuplicateDefinitionTests = class(TObject)
  strict private
    procedure AssertConfigError(const AOpts: TObject; const AKind: TCLPErrorKind; const ADetail: TCLPErrorDetailed);
  public
    [Test] procedure DuplicateShortNameRaisesConfigError;
    [Test] procedure AbbreviationCoveringLaterNameRaisesConfigError;
    [Test] procedure AbbreviationCoveringEarlierNameRaisesConfigError;
    [Test] procedure OverlapWithinOneSwitchIsAllowed;
    [Test] procedure DuplicatePositionRaisesConfigError;
    [Test] procedure RequiredAfterOptionalUsesPositionOrderNotDeclarationOrder;
    [Test] procedure RequiredAfterOptionalDetectedWhenDeclaredInReverse;
  end;

implementation

procedure TDuplicateDefinitionTests.AssertConfigError(const AOpts: TObject; const AKind: TCLPErrorKind;
  const ADetail: TCLPErrorDetailed);
begin
  var LParser := CreateCommandLineParser;
  try
    try
      LParser.Parse('', AOpts);
      Assert.Fail('ECLPConfigurationError expected');
    except
      on E: ECLPConfigurationError do
      begin
        Assert.AreEqual(Integer(AKind), Integer(E.ErrorInfo.Kind), 'Kind');
        Assert.AreEqual(Integer(ADetail), Integer(E.ErrorInfo.Detailed), 'Detailed');
      end;
    end;
  finally
    AOpts.Free;
  end;
end;

procedure TDuplicateDefinitionTests.DuplicateShortNameRaisesConfigError;
begin
  // Used to escape as a bare EListError ('Duplicates not allowed').
  AssertConfigError(TDuplicateShortName.Create, ekDuplicateName, edDuplicateSwitchName);
end;

procedure TDuplicateDefinitionTests.AbbreviationCoveringLaterNameRaisesConfigError;
begin
  // Used to silently re-route '-ver' to Verbose.
  AssertConfigError(TAbbreviationAfterName.Create, ekDuplicateName, edDuplicateSwitchName);
end;

procedure TDuplicateDefinitionTests.AbbreviationCoveringEarlierNameRaisesConfigError;
begin
  AssertConfigError(TAbbreviationBeforeName.Create, ekDuplicateName, edDuplicateSwitchName);
end;

procedure TDuplicateDefinitionTests.OverlapWithinOneSwitchIsAllowed;
begin
  var LParser := CreateCommandLineParser;
  var LOpts := TOwnNameOverlap.Create;
  try
    Assert.IsTrue(LParser.Parse('-a', LOpts), LParser.ErrorInfo.Text);
    Assert.IsTrue(LOpts.AutoTest);
  finally
    LOpts.Free;
  end;
end;

procedure TDuplicateDefinitionTests.DuplicatePositionRaisesConfigError;
begin
  // Used to be accepted, with one of the two properties never receiving a value.
  AssertConfigError(TDuplicatePosition.Create, ekPositionalsBadlyDefined, edDuplicatePosition);
end;

procedure TDuplicateDefinitionTests.RequiredAfterOptionalUsesPositionOrderNotDeclarationOrder;
begin
  // Used to raise edRequiredAfterOptional, because the check followed the
  // property declaration order.
  var LParser := CreateCommandLineParser;
  var LOpts := TRequiredFirstDeclaredLast.Create;
  try
    Assert.IsTrue(LParser.Parse('one', LOpts), LParser.ErrorInfo.Text);
    Assert.AreEqual('one', LOpts.First);
    Assert.AreEqual('', LOpts.Second);
  finally
    LOpts.Free;
  end;
end;

procedure TDuplicateDefinitionTests.RequiredAfterOptionalDetectedWhenDeclaredInReverse;
begin
  AssertConfigError(TRequiredSecondDeclaredFirst.Create, ekPositionalsBadlyDefined, edRequiredAfterOptional);
end;

end.
