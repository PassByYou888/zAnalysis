unit _465_FastDeck;

{

  465 - the two page-frame helpers the scene needs.

  TFastScene draws its five pages through DeckHeader and DeckPageFooter, which
  live in LearnDemo.Deck together with the FMX deck shell.  This build is a VCL
  window, so the two helpers are copied here verbatim - same geometry, same
  colours, same strings - and the binary stays VCL only.  Page numbers and page
  names are passed in by the scene, so nothing here needs to know which page it
  is drawing.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  SysUtils, Types,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit;

procedure DeckHeader(const C: TLearnCanvas; const Width: Integer;
  const PageNo, PageCount: Integer; const PageName, Title, ValueLine,
  SubLine: string; const Accent: TRColor);

procedure DeckPageFooter(const C: TLearnCanvas; const Width, Height: Integer;
  const PageNo, PageCount: Integer; const PageName, Text: string);

{ The scene writes one diagnostic file (the pipeline probe).  It goes beside the
  executable like every other run-time file of this suite, so the binary folder
  stays one flat, copyable set.  A diagnostic must never be able to fail the
  demo, hence the bare try/except. }
function DemoPath(const DemoFolder, FileName: string): string;

implementation

{ the delphi unit pulled System.IOUtils for the path helpers, but DemoPath only
  needs ExtractFilePath and ParamStr, which sysutils already brings in; fpc has
  no System.IOUtils and the dependency is dropped with no change in behaviour }

procedure DeckHeader(const C: TLearnCanvas; const Width: Integer;
  const PageNo, PageCount: Integer; const PageName, Title, ValueLine,
  SubLine: string; const Accent: TRColor);
var
  Ride: string;
begin
  DrawVDemoHeader(C, Title, ValueLine, SubLine, Accent);
  Ride := '第 ' + IntToStr(PageNo) + ' / ' + IntToStr(PageCount) + ' 页 · '
    + PageName;
  { the header helper paints the title block to the full width, so the page tag
    is cleared first: without that the tag sits on top of the value line }
  C.FillRect(Width - 236, 8, Width - 20, 34, VDemoBg);
  C.DrawText(Ride, Width - 232, 15, 11, Accent);
end;

procedure DeckPageFooter(const C: TLearnCanvas; const Width, Height: Integer;
  const PageNo, PageCount: Integer; const PageName, Text: string);
begin
  DrawVFooter(C, '第 ' + IntToStr(PageNo) + '/' + IntToStr(PageCount) + ' 页 · '
    + PageName + '  /  ' + Text);
  C.DrawText('左右方向键 或 1..9 翻页', Width - 250, Height - 47, 9, VDemoMuted);
end;

function DemoPath(const DemoFolder, FileName: string): string;
begin
  { DemoFolder is kept for the call sites only: the demo name already travels
    inside FileName, so no per-demo folder is created. }
  try
    Result := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))) + FileName;
  except
    Result := FileName;
  end;
end;

end.
