object BareForm: TBareForm
  Left = 0
  Top = 0
  Position = poScreenCenter
  Caption = '379 边坡巡检 · 裸地'
  ClientHeight = 1000
  ClientWidth = 1600
  Color = 1974824
  Font.Charset = GB2312_CHARSET
  Font.Color = 15986150
  Font.Height = -13
  Font.Name = 'Microsoft YaHei UI'
  Font.Style = []
  OnCreate = FormCreate
  OnResize = FormResize
  OnDestroy = FormDestroy
  object pnlTop: TPanel
    Left = 0
    Top = 0
    Width = 1600
    Height = 86
    Align = alTop
    BevelOuter = bvNone
    Color = 1974824
    TabOrder = 0
    object lblKicker: TLabel
      Left = 24
      Top = 10
      Width = 420
      Height = 17
      Caption = '边坡巡检 · 一张坡面照片判断裸露程度'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object lblTitle: TLabel
      Left = 24
      Top = 30
      Width = 700
      Height = 30
      Caption = '裸地巡检：六张照片切成三十档'
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -24
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblSub: TLabel
      Left = 24
      Top = 64
      Width = 800
      Height = 17
      Caption = '六张实拍：新植被、轻度裸露、草皮稀疏、片蚀、沟蚀、完全裸露'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object lblPage: TLabel
      Left = 1480
      Top = 22
      Width = 96
      Height = 20
      Alignment = taRightJustify
      Caption = 'PAGE 1 / 5'
      Font.Charset = GB2312_CHARSET
      Font.Color = 12964175
      Font.Height = -15
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
  end
  object pnlKpi: TPanel
    Left = 0
    Top = 86
    Width = 1600
    Height = 96
    Align = alTop
    BevelOuter = bvNone
    Color = 1974824
    TabOrder = 1
    object lblK1v: TLabel
      Left = 24
      Top = 8
      Width = 120
      Height = 34
      Caption = '6 张'
      Font.Charset = GB2312_CHARSET
      Font.Color = 12964175
      Font.Height = -27
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblK1c: TLabel
      Left = 24
      Top = 46
      Width = 220
      Height = 17
      Caption = '六组现场照片（按名排序）'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object lblK2v: TLabel
      Left = 300
      Top = 8
      Width = 120
      Height = 34
      Caption = '30 档'
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -27
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblK2c: TLabel
      Left = 300
      Top = 46
      Width = 220
      Height = 17
      Caption = '切片后的检查档（附带评分）'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object lblK3v: TLabel
      Left = 576
      Top = 8
      Width = 120
      Height = 34
      Caption = '1.17 档'
      Font.Charset = GB2312_CHARSET
      Font.Color = 4169954
      Font.Height = -27
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblK3c: TLabel
      Left = 576
      Top = 46
      Width = 240
      Height = 17
      Caption = '与人工标准的平均档位差（0 最准）'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object lblK4v: TLabel
      Left = 852
      Top = 8
      Width = 120
      Height = 34
      Caption = '3 路'
      Font.Charset = GB2312_CHARSET
      Font.Color = 8044643
      Font.Height = -27
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblK4c: TLabel
      Left = 852
      Top = 46
      Width = 260
      Height = 17
      Caption = '四口径（本 demo 给流程，不抓 BUG）'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
  end
  object pnlRight: TPanel
    Left = 1240
    Top = 182
    Width = 360
    Height = 818
    Align = alRight
    BevelOuter = bvNone
    Color = 1974824
    TabOrder = 2
    object btnP1: TButton
      Left = 12
      Top = 8
      Width = 336
      Height = 24
      Caption = '总览 · 六组巡检'
      TabOrder = 0
      OnClick = btnPageClick
      Tag = 1
    end
    object btnP2: TButton
      Left = 12
      Top = 38
      Width = 336
      Height = 24
      Caption = 'R1 · 粗判'
      TabOrder = 1
      OnClick = btnPageClick
      Tag = 2
    end
    object btnP3: TButton
      Left = 12
      Top = 68
      Width = 336
      Height = 24
      Caption = 'R2 · 细充盈'
      TabOrder = 2
      OnClick = btnPageClick
      Tag = 3
    end
    object btnP4: TButton
      Left = 12
      Top = 98
      Width = 336
      Height = 24
      Caption = 'R3 · 邻域 Otsu'
      TabOrder = 3
      OnClick = btnPageClick
      Tag = 4
    end
    object btnP5: TButton
      Left = 12
      Top = 128
      Width = 336
      Height = 24
      Caption = 'R4 · 移除小块'
      TabOrder = 4
      OnClick = btnPageClick
      Tag = 5
    end
    object btnP6: TButton
      Left = 12
      Top = 158
      Width = 336
      Height = 24
      Caption = '闭环 · 工单与台账'
      TabOrder = 5
      OnClick = btnPageClick
      Tag = 6
    end
    object lblDetail: TLabel
      Left = 12
      Top = 212
      Width = 300
      Height = 17
      Caption = '明细（滚动查看全部档位）'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object sgDetail: TStringGrid
      Left = 12
      Top = 234
      Width = 336
      Height = 210
      Color = 2435633
      ColCount = 3
      DefaultRowHeight = 22
      FixedCols = 0
      RowCount = 2
      Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goRowSelect, goThumbTracking]
      ScrollBars = ssVertical
      TabOrder = 5
      OnDrawCell = DrawCell
    end
    object lblMemo: TLabel
      Left = 12
      Top = 454
      Width = 300
      Height = 17
      Caption = '口径与结论'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object mmo: TMemo
      Left = 12
      Top = 476
      Width = 336
      Height = 250
      BorderStyle = bsNone
      Color = 2435633
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
      ReadOnly = True
      ScrollBars = ssVertical
      TabOrder = 6
    end
    object btnCsv: TButton
      Left = 12
      Top = 742
      Width = 160
      Height = 36
      Caption = '导出读数（CSV）'
      TabOrder = 7
      OnClick = btnCsvClick
    end
    object btnLedger: TButton
      Left = 188
      Top = 742
      Width = 160
      Height = 36
      Caption = '写入台账'
      TabOrder = 8
      OnClick = btnLedgerClick
    end
  end
  object pnlBody: TPanel
    Left = 0
    Top = 182
    Width = 1240
    Height = 818
    Align = alClient
    BevelOuter = bvNone
    Color = 1974824
    TabOrder = 3
    object pnlP1: TPanel
      Left = 0
      Top = 0
      Width = 1240
      Height = 818
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      TabOrder = 0
      object lblPhotoHdr: TLabel
        Left = 8
        Top = 4
        Width = 400
        Height = 17
        Caption = '六组照片（组名 · 评分 · 档位 · 备注）'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object pbPhotos: TPaintBox
        Left = 8
        Top = 26
        Width = 1216
        Height = 150
        OnPaint = PaintPhotos
      end
      object lblGridHdr: TLabel
        Left = 8
        Top = 182
        Width = 500
        Height = 17
        Caption = '三十个检查档：评分、档位与建议（按评分降序）'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object sgGrid: TStringGrid
        Left = 8
        Top = 204
        Width = 1216
        Height = 340
        Color = 2435633
        Anchors = [akLeft, akTop, akRight]
        ColCount = 5
        DefaultRowHeight = 23
        FixedCols = 0
        RowCount = 31
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goRowSelect, goThumbTracking]
        ScrollBars = ssVertical
        TabOrder = 0
        OnDrawCell = DrawCell
      end
      object lblBarsHdr: TLabel
        Left = 8
        Top = 552
        Width = 500
        Height = 17
        Caption = '三口径的评分与档位差（越小越准）'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object pbBars: TPaintBox
        Left = 8
        Top = 574
        Width = 1216
        Height = 200
        Anchors = [akLeft, akTop, akRight]
        OnPaint = PaintBars
      end
    end
    object pnlRoute: TPanel
      Left = 0
      Top = 0
      Width = 1240
      Height = 818
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      TabOrder = 1
      Visible = False
      object lblRouteHdr: TLabel
        Left = 8
        Top = 4
        Width = 600
        Height = 17
        Caption = 'R1 · 粗判：五组读数与三档判定'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object pbRoute: TPaintBox
        Left = 8
        Top = 26
        Width = 1216
        Height = 300
        OnPaint = PaintRoute
      end
      object lblGroupHdr: TLabel
        Left = 8
        Top = 336
        Width = 500
        Height = 17
        Caption = '档位分组（按判定归并）'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object sgGroup: TStringGrid
        Left = 8
        Top = 362
        Width = 1216
        Height = 150
        Color = 2435633
        Anchors = [akLeft, akTop, akRight]
        ColCount = 4
        DefaultRowHeight = 24
        FixedCols = 0
        RowCount = 5
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goRowSelect]
        TabOrder = 0
        OnDrawCell = DrawCell
      end
      object lblRouteNote: TLabel
        Left = 8
        Top = 522
        Width = 1216
        Height = 90
        AutoSize = False
        Caption = '本口径的口径注释'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -13
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
        WordWrap = True
      end
    end
    object pnlP5: TPanel
      Left = 0
      Top = 0
      Width = 1240
      Height = 818
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      TabOrder = 2
      Visible = False
      object lblLedgerHdr: TLabel
        Left = 8
        Top = 4
        Width = 600
        Height = 17
        Caption = '闭环：三十档的工单与台账（预算池 119,453 元）'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object sgLedger: TStringGrid
        Left = 8
        Top = 32
        Width = 1216
        Height = 380
        Color = 2435633
        Anchors = [akLeft, akTop, akRight]
        ColCount = 5
        DefaultRowHeight = 23
        FixedCols = 0
        RowCount = 31
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goRowSelect, goThumbTracking]
        ScrollBars = ssVertical
        TabOrder = 0
        OnDrawCell = DrawCell
      end
      object lblFoot: TLabel
        Left = 8
        Top = 420
        Width = 1216
        Height = 100
        AutoSize = False
        Caption = '台账口径：每档一行，成本按档位与预算池折算；写入后可在 ledger.csv 复查。'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -13
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
        WordWrap = True
      end
    end
  end
end
