unit mnSynHighlighterMarkdown;
{$mode objfpc}{$H+}
{**
 *
 *  This file is part of the "Mini Library"
 *
 * @url       http://www.sourceforge.net/projects/minilib
 * @license   modifiedLGPL (modified of http://www.gnu.org/licenses/lgpl.html)
 *            See the file COPYING.MLGPL, included in this distribution,
 * @author    Zaher Dirkey
 *
 *  Markdown language highlighter (CommonMark style).
 *  Written from scratch, based on the TSynMultiProcSyn framework of Nim/Py/LSL.
 *  ref: https://commonmark.org/
 *
 *}

interface

uses
  Classes, SysUtils,
  SynEdit, SynEditTypes,
  SynEditHighlighter, mnSynHighlighterMultiProc;

type

  { TMDProcessor }

  TMDProcessor = class(TCommonSynProcessor)
  private
    FCodeBlockFence: string; //``` or ~~~ fence that opened a code block
  protected
    function GetIdentChars: TSynIdentChars; override;
    function GetEndOfLineAttribute: TSynHighlighterAttributes; override;
    procedure Created; override;
  public
    procedure HeadingProc; //  # heading .. ######
    procedure EmphasisProc; //* _ ` ~ (emphasis / code / strikethrough)
    procedure LinkProc; //[ link ](url) link text
    procedure QuoteProc; //> quote
    procedure DashProc; //- or -- or --- (hrule or list marker)
    procedure PlusProc; //+ list marker
    procedure BackslashProc; //\ escaped char
    procedure LessProc; //< html tag or <!-- comment
    procedure BangProc; //![ alt ](url) image link

    procedure Next; override;

    procedure Prepare; override;
    procedure MakeProcTable; override;
  end;

  { TmnSynMarkdownSyn }

  TmnSynMarkdownSyn = class(TSynMultiProcSyn)
  private
  protected
    function GetSampleSource: string; override;
  public
    class function GetLanguageName: string; override;
  public
    constructor Create(AOwner: TComponent); override;
    procedure InitProcessors; override;
  published
  end;

const

  SYNS_LangMarkdown = 'Markdown';
  SYNS_FilterMarkdown = 'Markdown Files (*.md)|*.md';

  cMarkdownSample =
      '# Heading 1'#13#10+
      '## Heading 2'#13#10+
      ''#13#10+
      'Some **bold** and _italic_ and `code` text.'#13#10+
      ''#13#10+
      '- list item'#13#10+
      '* list item'#13#10+
      '1. ordered'#13#10+
      ''#13#10+
      '> quote'#13#10+
      ''#13#10+
      '[link](https://example.com) and ![img](a.png)'#13#10+
      ''#13#10+
      '<!-- html comment -->'#13#10+
      ''#13#10+
      '---'#13#10+
      ''#13#10+
      '```pascal'#13#10+
      'begin'#13#10+
      '  writeln(42);'#13#10+
      'end.'#13#10+
      '```'#13#10+
      ''#13#10;

implementation

uses
  mnUtils;

procedure TMDProcessor.HeadingProc;
begin
  Inc(Parent.Run);
  while Parent.Peek in ['#'] do
    Inc(Parent.Run);
  Parent.FTokenID := tkDocument;
end;

procedure TMDProcessor.EmphasisProc;
var
  c: Char;
  IsCode, IsStrike: Boolean;
begin
  c := Parent.FLine[Parent.Run];
  IsCode := c = '`';
  IsStrike := c = '~';
  Inc(Parent.Run);

  if IsCode then
  begin
    // inline code `...`, possibly ``...``
    if Parent.Peek = '`' then
      Inc(Parent.Run);
    Parent.FTokenID := tkString;
    while Parent.Peek > #32 do
    begin
      if Parent.Peek = '`' then
      begin
        Inc(Parent.Run);
        break;
      end;
      Inc(Parent.Run);
    end;
    exit;
  end;

  if IsStrike then
  begin
    // strikethrough ~~...~~ or ~...~
    if Parent.Peek = '~' then
      Inc(Parent.Run);
    Parent.FTokenID := tkValue;
    while Parent.Peek > #32 do
    begin
      if Parent.Peek = '~' then
      begin
        Inc(Parent.Run);
        break;
      end;
      Inc(Parent.Run);
    end;
    exit;
  end;

  // emphasis *..* or _.._
  Parent.FTokenID := tkValue;
  while Parent.Peek > #32 do
  begin
    if Parent.Peek = c then
    begin
      Inc(Parent.Run);
      break;
    end;
    Inc(Parent.Run);
  end;
end;

procedure TMDProcessor.LinkProc;
begin
  Inc(Parent.Run);
  Parent.FTokenID := tkIdentifier;
end;

procedure TMDProcessor.QuoteProc;
begin
  Inc(Parent.Run);
  while Parent.Peek = '>' do
    Inc(Parent.Run); // >> nested quote
  Parent.FTokenID := tkComment;
end;

procedure TMDProcessor.DashProc;
begin
  Inc(Parent.Run);
  while Parent.Peek = '-' do
    Inc(Parent.Run); // - , -- , --- horizontal rule
  Parent.FTokenID := tkSymbol;
end;

procedure TMDProcessor.PlusProc;
begin
  Inc(Parent.Run);
  Parent.FTokenID := tkSymbol;
end;

procedure TMDProcessor.BackslashProc;
begin
  Inc(Parent.Run);
  Inc(Parent.Run); // escaped character
  Parent.FTokenID := tkSymbol;
end;

procedure TMDProcessor.LessProc;
begin
  Inc(Parent.Run);
  if Parent.Peek = '!' then
  begin
    // <!-- html comment -->
    Inc(Parent.Run);
    if Parent.Peek = '-' then
    begin
      Inc(Parent.Run);
      if Parent.Peek = '-' then
      begin
        Inc(Parent.Run);
        CommentMLProc;
        exit;
      end;
    end;
  end;
  Parent.FTokenID := tkProcessor;
end;

procedure TMDProcessor.BangProc;
begin
  Inc(Parent.Run);
  if Parent.Peek = '[' then
  begin
    Inc(Parent.Run);
    Parent.FTokenID := tkIdentifier;
  end
  else
    Parent.FTokenID := tkSymbol;
end;

procedure TMDProcessor.Next;
begin
  Parent.FTokenPos := Parent.Run;

  if Range = rscSpecialString then
  begin
    // inside code block, until the fence is found again
    if (Length(FCodeBlockFence) > 0) and ScanMatch(FCodeBlockFence) then
    begin
      SetRange(rscUnknown);
      FCodeBlockFence := '';
      Parent.FTokenID := tkProcessor;
    end
    else
    begin
      ScanToEOL;
      Parent.FTokenID := tkProcessor;
    end;
    exit;
  end;

  if Parent.Run = 0 then
  begin
    // line starting markers
    if Parent.Peek in ['`', '~'] then
    begin
      if ScanMatch('```') or ScanMatch('~~~') then
      begin
        FCodeBlockFence := Copy(Parent.FLine, 0, Parent.Run);
        SetRange(rscSpecialString);
        Parent.FTokenID := tkProcessor;
        exit;
      end;
    end
    else if Parent.Peek = '#' then
    begin
      HeadingProc;
      exit;
    end
    else if Parent.Peek = '>' then
    begin
      QuoteProc;
      exit;
    end;
  end;

  if (Parent.Peek in [#0, #10, #13]) then
    ProcTable[Parent.Peek]
  else case Range of
    rscComment:
      CommentMLProc;
    rscDocument:
      DocumentMLProc;
    rscSpecialComment:
      SpecialCommentMLProc;
    rscSpecialDocument:
      SpecialDocumentMLProc;
    rscStringSQ, rscStringDQ, rscStringBQ:
      StringProc;
  else
    if ProcTable[Parent.Peek] = nil then
    begin
      // regular text, render with the default attribute
      Parent.FTokenID := tkNull;
      ScanToEOL;
    end
    else
      ProcTable[Parent.Peek];
  end;
end;

procedure TMDProcessor.MakeProcTable;
var
  I: Char;
begin
  inherited;
  for I := #0 to #255 do
    case I of
      '`': ProcTable[I] := @EmphasisProc;
      '*': ProcTable[I] := @EmphasisProc;
      '~': ProcTable[I] := @EmphasisProc;
      '#': ProcTable[I] := @HeadingProc;
      '>': ProcTable[I] := @QuoteProc;
      '-': ProcTable[I] := @DashProc;
      '+': ProcTable[I] := @PlusProc;
      '\': ProcTable[I] := @BackslashProc;
      '<': ProcTable[I] := @LessProc;
      '!': ProcTable[I] := @BangProc;
      '[': ProcTable[I] := @LinkProc;
      ']': ProcTable[I] := @ControlProc;
      '(': ProcTable[I] := @ControlProc;
      ')': ProcTable[I] := @ControlProc;
      '0'..'9':
        ProcTable[I] := @NumberProc;
      'A'..'Z', 'a'..'z', '_':
        ProcTable[I] := @IdentProc;
    end;
end;

procedure TMDProcessor.Prepare;
begin
  inherited;
  SetRange(rscUnknown);
end;

function TMDProcessor.GetEndOfLineAttribute: TSynHighlighterAttributes;
begin
  if (Range = rscDocument) or (LastRange = rscDocument) then
    Result := Parent.DocumentAttri
  else
    Result := inherited GetEndOfLineAttribute;
end;

procedure TMDProcessor.Created;
begin
  inherited Created;
  CloseComment := '-->';
  CloseSpecialComment := '';
  CloseSpecialString := '';
  CloseSpecialDocument := '';
  FCodeBlockFence := '';
end;

function TMDProcessor.GetIdentChars: TSynIdentChars;
begin
  Result := TSynValidStringChars;
end;

constructor TmnSynMarkdownSyn.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FDefaultFilter := SYNS_FilterMarkdown;
end;

procedure TmnSynMarkdownSyn.InitProcessors;
begin
  inherited;
  Processors.Add(TMDProcessor.Create(Self, 'Markdown'));

  Processors.MainProcessor := Processors.Find('Markdown');
end;

class function TmnSynMarkdownSyn.GetLanguageName: string;
begin
  Result := 'Markdown';
end;

function TmnSynMarkdownSyn.GetSampleSource: string;
begin
  Result := cMarkdownSample;
end;

initialization
  RegisterPlaceableHighlighter(TmnSynMarkdownSyn);

end.
