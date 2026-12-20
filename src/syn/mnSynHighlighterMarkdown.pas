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
 *  Rules this processor must always keep, the whole editor hangs or crawls
 *  without them:
 *
 *  1. Do NOT call Parent.Peek inside a scanning loop. Peek() does
 *     `Length(FLine)` on a PChar, and that is a StrLen walk of the whole
 *     line, so one Peek per scanned char turns a line into O(n^2).
 *     Read Parent.FLine[Parent.Run] directly instead.
 *
 *  2. Every proc must either move Parent.Run forward or set FTokenID to
 *     tkNull. A proc that returns without moving Run emits a zero length
 *     token, GetEOL stays False and SynEdit asks for the next token again,
 *     forever.
 *
 *  3. Procs that scan for a closing delimiter must give up as cheaply as
 *     possible (a run of the same char, or a per line "no closing found"
 *     flag) and must degrade to a plain symbol instead of swallowing the
 *     line.
 *
 *  4. Anything that starts a token with a prefix, like ``` or ~~~, must call
 *     ScanToEOL right away when the marker is not followed by content. The
 *     ``` line of a fence that opens a code block is the classic case:
 *     returning with Run still on the marker emitted an empty token, the
 *     editor spun forever on it (the hang), and it also broke filling
 *     `Parent.FLine` with garbage.
 *
 *  States used:
 *    rscUnknown       plain text, inline markup handled per char
 *    rscComment       inside a <!-- multi line comment -->
 *    rscSpecialString inside a ``` or ~~~ fenced code block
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
    //per line caches, a failed lookup is remembered so we scan to the end of
    //the line only once, not once per opening char
    FNoCloseBracket: Boolean;
    FNoCloseAngle: Boolean;
    function FindFence(AFrom: Integer; out AChar: Char): Integer;
    function FenceRunLength(AStart: Integer): Integer;
  protected
    function GetIdentChars: TSynIdentChars; override;
    procedure Created; override;
  public
    procedure HeadingProc; //  # heading .. ######
    procedure EmphasisProc; //* _ ~ emphasis / strikethrough
    procedure CodeSpanProc; //` inline code
    procedure LinkProc; //[ text ](url) link text
    procedure ImageProc; //![ alt ](url) image link
    procedure QuoteProc; //> quote
    procedure DashProc; //- or -- or --- (hrule or list marker)
    procedure PlusProc; //+ list marker
    procedure BackslashProc; //\ escaped char
    procedure LessProc; //< html tag or <!-- comment
    procedure TextProc; //plain run of text
    procedure CodeBlockProc; //one line of a fenced code block

    function LineStartProc: Boolean;
    procedure Next; override;
    procedure SetLine(const NewValue: string; LineNumber: integer); override;
    procedure ResetRange; override;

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

const
  //up to 3 spaces may indent a fence
  cFenceIndent = 3;
  cFenceMinLength = 3;

function EndsLine(c: Char): Boolean; inline;
begin
  Result := (c = #0) or (c = #10) or (c = #13);
end;

procedure TMDProcessor.HeadingProc;
begin
  //the whole heading is one token, heading text included
  Parent.FTokenID := tkDocument;
  while Parent.FLine[Parent.Run] = '#' do
    Inc(Parent.Run);
  ScanToEOL;
end;

procedure TMDProcessor.EmphasisProc;
var
  c: Char;
  i, OpenLength: Integer;
begin
  c := Parent.FLine[Parent.Run];
  i := Parent.Run;
  while Parent.FLine[i] = c do
    Inc(i);
  OpenLength := i - Parent.Run;

  //look for the closing run, this stops on the first same char so it stays
  //linear: every scanned char either ends the loop or belongs to a span we
  //consume, and a failed search means there is no such char left on the line
  while not EndsLine(Parent.FLine[i]) and (Parent.FLine[i] <> c) do
    Inc(i);

  if Parent.FLine[i] = c then
  begin
    while Parent.FLine[i] = c do
      Inc(i);
    if i - Parent.Run > OpenLength then
    begin
      Parent.Run := i;
      Parent.FTokenID := tkValue;
      Exit;
    end;
  end;

  //no emphasis here, it is just a marker (`*` of a list, `~~` alone..)
  Inc(Parent.Run, OpenLength);
  Parent.FTokenID := tkSymbol;
end;

procedure TMDProcessor.CodeSpanProc;
var
  i, j, OpenLength: Integer;
begin
  //the opening run of backticks
  i := Parent.Run;
  while Parent.FLine[i] = '`' do
    Inc(i);
  OpenLength := i - Parent.Run;

  //a closing run must be at least as long as the opening one
  while not EndsLine(Parent.FLine[i]) do
  begin
    if Parent.FLine[i] = '`' then
    begin
      j := i;
      while Parent.FLine[j] = '`' do
        Inc(j);
      if j - i >= OpenLength then
      begin
        Parent.Run := j;
        Parent.FTokenID := tkString;
        Exit;
      end;
      i := j;
    end
    else
      Inc(i);
  end;

  //unmatched backticks are literal text
  Inc(Parent.Run, OpenLength);
  Parent.FTokenID := tkSymbol;
end;

procedure TMDProcessor.LinkProc;
var
  i: Integer;
begin
  //a failed lookup is remembered for the rest of the line
  if FNoCloseBracket then
  begin
    Inc(Parent.Run);
    Parent.FTokenID := tkSymbol;
    Exit;
  end;

  i := Parent.Run + 1;
  while not EndsLine(Parent.FLine[i]) and (Parent.FLine[i] <> ']') do
    Inc(i);

  if Parent.FLine[i] <> ']' then
  begin
    FNoCloseBracket := True;
    Inc(Parent.Run);
    Parent.FTokenID := tkSymbol;
    Exit;
  end;

  //[text] and, when present, the trailing (url)
  Inc(i);
  if Parent.FLine[i] = '(' then
  begin
    Inc(i);
    while not EndsLine(Parent.FLine[i]) and (Parent.FLine[i] <> ')') do
      Inc(i);
    if Parent.FLine[i] = ')' then
      Inc(i);
  end;

  Parent.Run := i;
  Parent.FTokenID := tkIdentifier;
end;

procedure TMDProcessor.ImageProc;
begin
  //! alone, or ![alt](url)
  if Parent.FLine[Parent.Run + 1] = '[' then
  begin
    Inc(Parent.Run);
    LinkProc;
  end
  else
  begin
    Inc(Parent.Run);
    Parent.FTokenID := tkSymbol;
  end;
end;

procedure TMDProcessor.QuoteProc;
begin
  Inc(Parent.Run);
  while Parent.FLine[Parent.Run] = '>' do
    Inc(Parent.Run); // >> nested quote
  Parent.FTokenID := tkComment;
end;

procedure TMDProcessor.DashProc;
begin
  Inc(Parent.Run);
  while Parent.FLine[Parent.Run] = '-' do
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
  //do not step over the terminator of a line ending with a backslash
  if not EndsLine(Parent.FLine[Parent.Run]) then
    Inc(Parent.Run); // escaped character
  Parent.FTokenID := tkSymbol;
end;

procedure TMDProcessor.LessProc;
var
  i: Integer;
begin
  //<!-- html comment --> , can continue on the next lines
  if (Parent.FLine[Parent.Run + 1] = '!') and
     (Parent.FLine[Parent.Run + 2] = '-') and
     (Parent.FLine[Parent.Run + 3] = '-') then
  begin
    Inc(Parent.Run, 4);
    CommentMLProc;
    Exit;
  end;

  //<tag> or <tag attr="x">
  if not FNoCloseAngle then
  begin
    i := Parent.Run + 1;
    while not EndsLine(Parent.FLine[i]) and (Parent.FLine[i] <> '>') do
      Inc(i);
    if Parent.FLine[i] = '>' then
    begin
      Parent.Run := i + 1;
      Parent.FTokenID := tkProcessor;
      Exit;
    end;
    FNoCloseAngle := True;
  end;

  Inc(Parent.Run);
  Parent.FTokenID := tkSymbol;
end;

procedure TMDProcessor.TextProc;
begin
  //plain text until the next char that has a proc of its own
  Parent.FTokenID := tkText;
  repeat
    Inc(Parent.Run);
  until EndsLine(Parent.FLine[Parent.Run]) or (ProcTable[Parent.FLine[Parent.Run]] <> @TextProc);
end;

function TMDProcessor.FindFence(AFrom: Integer; out AChar: Char): Integer;
var
  i: Integer;
begin
  AChar := #0;
  i := AFrom;
  while (i - AFrom < cFenceIndent) and (Parent.FLine[i] = ' ') do
    Inc(i);
  if Parent.FLine[i] in ['`', '~'] then
  begin
    AChar := Parent.FLine[i];
    Result := i;
  end
  else
    Result := -1;
end;

function TMDProcessor.FenceRunLength(AStart: Integer): Integer;
var
  c: Char;
  i: Integer;
begin
  c := Parent.FLine[AStart];
  i := AStart;
  while Parent.FLine[i] = c do
    Inc(i);
  Result := i - AStart;
end;

procedure TMDProcessor.CodeBlockProc;
var
  c: Char;
  i, n: Integer;
begin
  Parent.FTokenID := tkProcessor;

  if Parent.FLine[Parent.Run] = #0 then
  begin
    //end of the line, not a zero length token
    Parent.FTokenID := tkNull;
    Exit;
  end;

  //the closing fence has to start the line
  if Parent.Run = 0 then
  begin
    i := FindFence(0, c);
    if i >= 0 then
    begin
      n := FenceRunLength(i);
      //when the range was restored without the fence text we can not know
      //which one opened the block, and a different fence char means our
      //tracked fence is stale, accept a closing fence in both cases
      if (n >= cFenceMinLength) and
         ((FCodeBlockFence = '') or
          (c <> FCodeBlockFence[1]) or
          (n >= Length(FCodeBlockFence))) then
      begin
        Parent.Run := i + n;
        FCodeBlockFence := '';
        SetRange(rscUnknown);
        Exit;
      end;
    end;
  end;

  ScanToEOL;
end;

function TMDProcessor.LineStartProc: Boolean;
var
  c: Char;
  i, n: Integer;
begin
  //fenced code block, ``` or ~~~ or longer
  i := FindFence(0, c);
  if i >= 0 then
  begin
    n := FenceRunLength(i);
    if n >= cFenceMinLength then
    begin
      FCodeBlockFence := StringOfChar(c, n);
      Parent.Run := i + n;
      ScanToEOL; //the info string, ```pascal
      SetRange(rscSpecialString);
      Parent.FTokenID := tkProcessor;
      Result := True;
      Exit;
    end;
  end;

  case Parent.FLine[0] of
    '#':
      HeadingProc;
    '>':
      QuoteProc;
    '0'..'9':
      begin
        i := 0;
        while Parent.FLine[i] in ['0'..'9'] do
          Inc(i);
        //ordered list marker, only when it starts the line: 1. or 1)
        if (Parent.FLine[i] in ['.', ')']) and
           (EndsLine(Parent.FLine[i + 1]) or (Parent.FLine[i + 1] = ' ') or (Parent.FLine[i + 1] = #9)) then
        begin
          Parent.Run := i + 1;
          Parent.FTokenID := tkNumber;
        end
        else
          TextProc;
      end;
  else
    Result := False;
    Exit;
  end;
  Result := True;
end;

procedure TMDProcessor.Next;
var
  c: Char;
begin
  Parent.FTokenPos := Parent.Run;
  c := Parent.FLine[Parent.Run];

  //inside a fenced code block
  if Range = rscSpecialString then
  begin
    CodeBlockProc;
    Exit;
  end;

  //inside a <!-- multi line comment -->
  if Range = rscComment then
  begin
    if c = #0 then
    begin
      Parent.FTokenID := tkNull;
      Exit;
    end;
    Parent.FTokenID := tkComment;
    InternalCommentProc;
    Exit;
  end;

  if c = #0 then
  begin
    Parent.FTokenID := tkNull;
    Exit;
  end;

  if c in [#10, #13] then
  begin
    ProcTable[c];
    Exit;
  end;

  if (Parent.Run = 0) and LineStartProc then
    Exit;

  if ProcTable[c] = nil then
    TextProc
  else
    ProcTable[c];
end;

procedure TMDProcessor.MakeProcTable;
var
  I: Char;
begin
  inherited;
  //inherited gives us the space/null/line end procs and symbol/control for
  //punctuation, everything else is plain text
  for I := #0 to #255 do
    case I of
      '`': ProcTable[I] := @CodeSpanProc;
      '*', '_', '~': ProcTable[I] := @EmphasisProc;
      '-': ProcTable[I] := @DashProc;
      '+': ProcTable[I] := @PlusProc;
      '\': ProcTable[I] := @BackslashProc;
      '<': ProcTable[I] := @LessProc;
      '!': ProcTable[I] := @ImageProc;
      '[': ProcTable[I] := @LinkProc;
    end;

  //any char without a proc of its own is part of a text run, so TextProc
  //can swallow whole words/prose in one token
  for I := #0 to #255 do
    if ProcTable[I] = nil then
      ProcTable[I] := @TextProc;
end;

procedure TMDProcessor.Prepare;
begin
  inherited;
  SetRange(rscUnknown);
end;

procedure TMDProcessor.ResetRange;
begin
  inherited;
  SetRange(rscUnknown);
  FCodeBlockFence := '';
end;

procedure TMDProcessor.SetLine(const NewValue: string; LineNumber: integer);
begin
  inherited;
  FNoCloseBracket := False;
  FNoCloseAngle := False;
end;

procedure TMDProcessor.Created;
begin
  inherited Created;
  CloseComment := '-->';
  CloseSpecialComment := '';
  CloseSpecialString := '';
  CloseSpecialDocument := '';
  FCodeBlockFence := '';
  FNoCloseBracket := False;
  FNoCloseAngle := False;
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
