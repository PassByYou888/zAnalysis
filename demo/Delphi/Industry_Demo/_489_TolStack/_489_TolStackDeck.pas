unit _489_TolStackDeck;

{

  474 - the two page-frame helpers the scene needs.

  _489_TolStackScene draws its four pages through DeckHeader and DeckPageFooter, which
  live in LearnDemo.Deck together with the FMX deck shell.  This build is a VCL
  window, so the two helpers are copied here verbatim - same geometry, same
  colours, same strings - and the binary stays VCL only.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Types,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit;

procedure DeckHeader(const C: TLearnCanvas; const Width: Integer;
  const PageNo, PageCount: Integer; const PageName, Title, ValueLine,
  SubLine: string; const Accent: TRColor);

procedure DeckPageFooter(const C: TLearnCanvas; const Width, Height: Integer;
  const PageNo, PageCount: Integer; const PageName, Text: string);

implementation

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

end.
