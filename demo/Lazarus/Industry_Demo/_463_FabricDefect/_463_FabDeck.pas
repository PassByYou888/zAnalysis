unit _463_FabDeck;

{

  463 - the two page-frame helpers the scene needs.

  _463_FabricScene draws its six pages through DeckHeader and DeckPageFooter, which
  live in LearnDemo.Deck.  That unit also owns the FMX deck shell (TImage,
  TLayout, a form), and this build is a VCL window, so pulling it in would drag
  FMX into the executable.  The two helpers are copied here verbatim - same
  geometry, same colours, same strings - so the pages look exactly as the author
  drew them while the binary stays VCL only.

  If the deck ever changes its frame, this file must follow; the numbers below
  are the deck's, not a redesign.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  { plain unit names: fpc does not resolve the Delphi System.* prefixes }
  SysUtils, Types,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit;

{ Header band with the page chip on the right; identical geometry to the deck. }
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
