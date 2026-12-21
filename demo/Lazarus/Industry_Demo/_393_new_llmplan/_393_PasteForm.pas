unit _393_PasteForm;

{

  393 new llmplan - step 1 and step 2 of the price-sheet dialog.

  Copy the prompt, ask any chat model for a worldwide price list, paste the
  answer back, parse it into a model table, then hand that table to the deck.
  The parser itself lives in _393_PasteNlp; this unit only shows and collects.

  All controls come from _393_PasteForm.lfm; nothing here builds a control.

  Port notes, all three forced by the move from VCL to LCL:

    * DrawTextW is gone.  LCL exposes no DrawText, so PutText lays the text out
      with TCanvas.TextRect and a TTextStyle record: SingleLine + EndEllipsis
      for a caption, WordBreak for a paragraph.  The rect-driven alignment is
      the same, so the columns keep the widths the dfm was drawn with.

    * SetWindowTheme was only there to darken the memo scrollbar.  LCL has no
      equivalent for a non-themed control, and a themed scrollbar in a dark
      memo is a cosmetic miss, not a layout one, so the call is dropped and the
      memo keeps the system scrollbar.

    * The screenshot used to blit the desktop at the form's screen position.
      A test run has no foreground window, so the shot is taken through
      IndustryDemo.Host.CaptureForm, which asks the window for its own bitmap
      and falls back to a window-DC blit only when the window cannot answer.

}

{$mode delphi}{$H+}

interface

uses
  Classes, SysUtils, Math, Types, StrUtils,
  Graphics, Controls, Forms, StdCtrls, Grids, ExtCtrls, Clipbrd, Dialogs,
  Z.Cost.LlmPlan, _393_PasteNlp, _393_PastePrompt, IndustryDemo.Host;

type
  TPasteForm = class(TForm)
    pnlHead: TPanel;
    lblTag: TLabel;
    lblTitle: TLabel;
    lblSub: TLabel;
    btnTab1: TButton;
    btnTab2: TButton;
    pnlBody: TPanel;
    pnlStep1: TPanel;
    memoPrompt: TMemo;
    pnlCopy: TPanel;
    btnCopy: TButton;
    lblCopyHint: TLabel;
    pnlStep2: TPanel;
    lblPasteCap: TLabel;
    memoPaste: TMemo;
    btnLoadSample: TButton;
    btnParse: TButton;
    lblStat: TLabel;
    sgParsed: TStringGrid;
    pnlFoot: TPanel;
    lblFootText: TLabel;
    btnCancel: TButton;
    btnApply: TButton;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure btnCopyClick(Sender: TObject);
    procedure btnTab1Click(Sender: TObject);
    procedure btnTab2Click(Sender: TObject);
    procedure btnCancelClick(Sender: TObject);
    procedure btnLoadSampleClick(Sender: TObject);
    procedure btnParseClick(Sender: TObject);
    procedure btnApplyClick(Sender: TObject);
    procedure sgParsedDrawCell(Sender: TObject; ACol, ARow: Integer;
      Rect: TRect; State: TGridDrawState);
  private
    FModels: TLlmParsedModels;
    FStat: TLlmParseStat;
    procedure DoParse;
    procedure FillGrid;
    procedure StyleGrid;
  public
    function GetPasteText: string;
    procedure LoadPasted(const AText: string);
    procedure ShowTab(const AIndex: Integer);
    function SaveShot(const AFile: string): Boolean;
    property Models: TLlmParsedModels read FModels;
    property PasteText: string read GetPasteText;
    property Stat: TLlmParseStat read FStat;
  end;

implementation

{$R *.lfm}

const
  CBg     = 1974824;
  CCard   = 2435633;
  CInk    = 15986150;
  CMuted  = 10852491;
  CAccent = 12964175;
  CGood   = 4169954;
  CWarm   = 3233791;
  CLine   = 2960424;

  ColCaptions: array [0 .. 7] of string =
    ('模型', '厂商', '输入 元/M', '输出 元/M', '缓存 元/M', '上下文', '能力分', '置信');

{ One line of text inside ARect.  SingleLine plus EndEllipsis is what
  DT_SINGLELINE or DT_END_ELLIPSIS asked the old DrawTextW for. }
procedure PutText(ACanvas: TCanvas; const ARect: TRect; const AText: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean;
  const AAlign: TAlignment);
var
  St: TTextStyle;
  R: TRect;
begin
  ACanvas.Font.Name := 'Microsoft YaHei UI';
  ACanvas.Font.Size := ASize;
  ACanvas.Font.Color := AColor;
  if ABold then
    ACanvas.Font.Style := [fsBold]
  else
    ACanvas.Font.Style := [];
  ACanvas.Brush.Style := bsClear;
  R := ARect;
  InflateRect(R, -6, 0);
  St := ACanvas.TextStyle;
  St.SingleLine := True;
  St.EndEllipsis := True;
  St.Clipping := True;
  St.Layout := tlCenter;
  St.Alignment := AAlign;
  ACanvas.TextRect(R, R.Left, R.Top, AText, St);
  ACanvas.Brush.Style := bsSolid;
end;

function AlignOf(const ACol: Integer): TAlignment;
begin
  if ACol >= 2 then
    Result := taRightJustify
  else
    Result := taLeftJustify;
end;

{ ------------------------------------------------------------------- shell }

procedure TPasteForm.FormCreate(Sender: TObject);
begin
  Caption := '393 价目表 · 提示词 → 粘贴 → 解析';
  memoPrompt.Lines.Text := PromptTemplate;
  memoPaste.Lines.Text := GlobalSampleText;
  StyleGrid;
  DoParse;
end;

procedure TPasteForm.FormDestroy(Sender: TObject);
begin
  FModels := nil;
end;

function TPasteForm.GetPasteText: string;
begin
  Result := memoPaste.Text;
end;

procedure TPasteForm.ShowTab(const AIndex: Integer);
begin
  pnlStep1.Visible := AIndex = 0;
  pnlStep2.Visible := AIndex <> 0;
  btnTab1.Font.Color := IfThen(AIndex = 0, CAccent, CInk);
  btnTab2.Font.Color := IfThen(AIndex = 0, CInk, CAccent);
  { only steal the focus once the dialog is on screen: setting it on a form
    that is not shown yet used to raise EInvalidOperation "Cannot focus a
    disabled or invisible window" when the sheet was reopened from the deck }
  if (AIndex <> 0) and Visible and memoPaste.CanFocus then
    memoPaste.SetFocus;
end;

procedure TPasteForm.LoadPasted(const AText: string);
begin
  if AText <> '' then
    memoPaste.Lines.Text := AText;
  DoParse;
  ShowTab(1);
end;

procedure TPasteForm.btnTab1Click(Sender: TObject);
begin
  ShowTab(0);
end;

procedure TPasteForm.btnTab2Click(Sender: TObject);
begin
  ShowTab(1);
end;

procedure TPasteForm.btnCancelClick(Sender: TObject);
begin
  ModalResult := mrCancel;
end;

{ ------------------------------------------------------------------- shots }

function TPasteForm.SaveShot(const AFile: string): Boolean;
begin
  Result := CaptureForm(Self, AFile);
end;

procedure TPasteForm.btnCopyClick(Sender: TObject);
begin
  Clipboard.AsText := memoPrompt.Text;
  lblCopyHint.Font.Color := CGood;
  lblCopyHint.Caption := '已复制到剪贴板 · 把这段话发给任意大模型，再回到「② 粘贴解析」';
end;

procedure TPasteForm.btnLoadSampleClick(Sender: TObject);
begin
  memoPaste.Lines.Text := GlobalSampleText;
  lblCopyHint.Font.Color := CMuted;
  DoParse;
end;

procedure TPasteForm.btnParseClick(Sender: TObject);
begin
  DoParse;
end;

procedure TPasteForm.btnApplyClick(Sender: TObject);
begin
  if Length(FModels) = 0 then
    begin
      lblStat.Font.Color := CWarm;
      lblStat.Caption := '还没解析出模型：先把大模型的整段回答粘到上面的框里，再点「解析价表」';
      Exit;
    end;
  ModalResult := mrOk;
end;

{ ------------------------------------------------------------------ parser }

procedure TPasteForm.DoParse;
var
  Log: TStringList;
  Text: string;
begin
  Text := memoPaste.Text;
  Log := TStringList.Create;
  try
    FModels := ParsePasteModels(Text, Log, FStat);
  finally
    Log.Free;
  end;

  FillGrid;
  btnApply.Enabled := Length(FModels) > 0;

  if Length(FModels) = 0 then
    begin
      lblStat.Font.Color := CWarm;
      lblStat.Caption := Format('没认出价目表（%d 行里只找到 %d 个候选）。把整段回答原样粘进来，表格、项目符号都行',
        [FStat.TotalLines, FStat.CandidateLines]);
      Exit;
    end;

  lblStat.Font.Color := CInk;
  lblStat.Caption := Format('解析出 %d 个模型 · %s 列 %d · 平均置信 %.2f · 丢弃 %d 行%s',
    [Length(FModels), FStat.Mode, FStat.Columns, FStat.MeanConfidence,
     FStat.RejectedLines, IfThen(FStat.HeaderFound, ' · 已认出表头', '')]);
end;

procedure TPasteForm.StyleGrid;
begin
  sgParsed.DefaultDrawing := False;
  sgParsed.FixedColor := CCard;
  sgParsed.Color := CBg;
  sgParsed.ColCount := Length(ColCaptions);
  sgParsed.RowCount := 2;
  sgParsed.FixedRows := 1;
  sgParsed.FixedCols := 0;
  sgParsed.DefaultRowHeight := 22;
  sgParsed.RowHeights[0] := 26;
  sgParsed.ColWidths[0] := 296;
  sgParsed.ColWidths[1] := 170;
  sgParsed.ColWidths[2] := 96;
  sgParsed.ColWidths[3] := 96;
  sgParsed.ColWidths[4] := 96;
  sgParsed.ColWidths[5] := 96;
  sgParsed.ColWidths[6] := 84;
  sgParsed.ColWidths[7] := 112;
  sgParsed.Cells[0, 0] := ColCaptions[0];
  sgParsed.Cells[1, 0] := ColCaptions[1];
  sgParsed.Cells[2, 0] := ColCaptions[2];
  sgParsed.Cells[3, 0] := ColCaptions[3];
  sgParsed.Cells[4, 0] := ColCaptions[4];
  sgParsed.Cells[5, 0] := ColCaptions[5];
  sgParsed.Cells[6, 0] := ColCaptions[6];
  sgParsed.Cells[7, 0] := ColCaptions[7];
end;

procedure TPasteForm.FillGrid;
var
  I: Integer;
begin
  sgParsed.RowCount := Max(2, Length(FModels) + 1);
  for I := 0 to Length(FModels) - 1 do
    begin
      sgParsed.Cells[0, I + 1] := FModels[I].Name;
      sgParsed.Cells[1, I + 1] := FModels[I].Vendor;
      sgParsed.Cells[2, I + 1] := FormatFloat('0.00', FModels[I].InPrice);
      sgParsed.Cells[3, I + 1] := FormatFloat('0.00', FModels[I].OutPrice);
      if FModels[I].CachePrice > 0 then
        sgParsed.Cells[4, I + 1] := FormatFloat('0.000', FModels[I].CachePrice)
      else
        sgParsed.Cells[4, I + 1] := '—';
      if FModels[I].ContextK >= 1000 then
        sgParsed.Cells[5, I + 1] := FormatFloat('0.##', FModels[I].ContextK / 1000) + 'M'
      else if FModels[I].ContextK > 0 then
        sgParsed.Cells[5, I + 1] := FormatFloat('0.#', FModels[I].ContextK) + 'K'
      else
        sgParsed.Cells[5, I + 1] := '—';
      sgParsed.Cells[6, I + 1] := FormatFloat('0.0', FModels[I].Score);
      sgParsed.Cells[7, I + 1] := FormatFloat('0.00', FModels[I].Confidence);
    end;
end;

procedure TPasteForm.sgParsedDrawCell(Sender: TObject; ACol, ARow: Integer;
  Rect: TRect; State: TGridDrawState);
var
  G: TStringGrid;
  R: TRect;
begin
  G := Sender as TStringGrid;
  R := Rect;
  if ARow = 0 then
    begin
      G.Canvas.Brush.Color := CCard;
      G.Canvas.FillRect(R);
      PutText(G.Canvas, R, G.Cells[ACol, ARow], 9, CAccent, True,
        AlignOf(ACol));
      Exit;
    end;
  if ARow = G.Row then
    G.Canvas.Brush.Color := CLine
  else
    G.Canvas.Brush.Color := CBg;
  G.Canvas.FillRect(R);
  PutText(G.Canvas, R, G.Cells[ACol, ARow], 9,
    IfThen(ACol = 0, CInk, CMuted), ACol = 0,
    AlignOf(ACol));
end;

end.
