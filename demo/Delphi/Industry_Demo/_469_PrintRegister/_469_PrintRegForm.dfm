object RegForm: TRegForm
  Left = 0
  Top = 0
  Caption = '469 四色套准 - 谁的版在爬'
  ClientHeight = 900
  ClientWidth = 1360
  Color = 1974824
  Constraints.MinHeight = 760
  Constraints.MinWidth = 1180
  DoubleBuffered = True
  Font.Charset = GB2312_CHARSET
  Font.Color = 15986150
  Font.Height = -13
  Font.Name = 'Microsoft YaHei UI'
  Font.Style = []
  Position = poScreenCenter
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  OnResize = FormResize
  TextHeight = 17
  object pnlHead: TPanel
    Left = 0
    Top = 0
    Width = 1360
    Height = 88
    Align = alTop
    BevelOuter = bvNone
    Color = 1974824
    ParentBackground = False
    ParentColor = False
    TabOrder = 0
    object lblTitle: TLabel
      Left = 22
      Top = 10
      Width = 640
      Height = 30
      Caption = '四色套准 · 谁的版在爬'
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -21
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblSub: TLabel
      Left = 24
      Top = 50
      Width = 900
      Height = 18
      Caption = '24 张印张 · 4 块版对 K 基准 · 公差 ±0.100 mm · 1 px = 0.05 mm'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
    object lblPage: TLabel
      Left = 1176
      Top = 14
      Width = 168
      Height = 24
      Alignment = taRightJustify
      Caption = 'PAGE 1 / 4'
      Font.Charset = GB2312_CHARSET
      Font.Color = 3970800
      Font.Height = -17
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblDeck: TLabel
      Left = 1176
      Top = 46
      Width = 168
      Height = 17
      Alignment = taRightJustify
      Caption = '469 print register'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -11
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
  end
  object pnlKpi: TPanel
    Left = 0
    Top = 88
    Width = 1360
    Height = 88
    Align = alTop
    BevelOuter = bvNone
    Color = 1974824
    ParentBackground = False
    ParentColor = False
    TabOrder = 1
    object pnlK1: TPanel
      Left = 14
      Top = 8
      Width = 326
      Height = 72
      BevelOuter = bvNone
      Color = 2435633
      ParentBackground = False
      ParentColor = False
      TabOrder = 0
      object lblK1v: TLabel
        Left = 14
        Top = 6
        Width = 296
        Height = 36
        Caption = '-'
        Font.Charset = GB2312_CHARSET
        Font.Color = 14921695
        Font.Height = -26
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object lblK1c: TLabel
        Left = 14
        Top = 44
        Width = 296
        Height = 18
        Caption = '最差版 Cpk'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
      end
    end
    object pnlK2: TPanel
      Left = 348
      Top = 8
      Width = 326
      Height = 72
      BevelOuter = bvNone
      Color = 2435633
      ParentBackground = False
      ParentColor = False
      TabOrder = 1
      object lblK2v: TLabel
        Left = 14
        Top = 6
        Width = 296
        Height = 36
        Caption = '-'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -26
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object lblK2c: TLabel
        Left = 14
        Top = 44
        Width = 296
        Height = 18
        Caption = '超差样本'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
      end
    end
    object pnlK3: TPanel
      Left = 682
      Top = 8
      Width = 326
      Height = 72
      BevelOuter = bvNone
      Color = 2435633
      ParentBackground = False
      ParentColor = False
      TabOrder = 2
      object lblK3v: TLabel
        Left = 14
        Top = 6
        Width = 296
        Height = 36
        Caption = '-'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15376570
        Font.Height = -26
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object lblK3c: TLabel
        Left = 14
        Top = 44
        Width = 296
        Height = 18
        Caption = '整体漂移'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
      end
    end
    object pnlK4: TPanel
      Left = 1016
      Top = 8
      Width = 330
      Height = 72
      BevelOuter = bvNone
      Color = 2435633
      ParentBackground = False
      ParentColor = False
      TabOrder = 3
      object lblK4v: TLabel
        Left = 14
        Top = 6
        Width = 300
        Height = 36
        Caption = '-'
        Font.Charset = GB2312_CHARSET
        Font.Color = 5925611
        Font.Height = -26
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object lblK4c: TLabel
        Left = 14
        Top = 44
        Width = 300
        Height = 18
        Caption = '判定'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
      end
    end
  end
  object pnlNav: TPanel
    Left = 0
    Top = 176
    Width = 1360
    Height = 40
    Align = alTop
    BevelOuter = bvNone
    Color = 1974824
    ParentBackground = False
    ParentColor = False
    TabOrder = 2
    object btnP1: TButton
      Tag = 0
      Left = 14
      Top = 6
      Width = 110
      Height = 28
      Caption = '① 总览'
      Font.Charset = GB2312_CHARSET
      Font.Color = 3970800
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
      TabOrder = 0
      OnClick = btnPageClick
    end
    object btnP2: TButton
      Tag = 1
      Left = 134
      Top = 6
      Width = 110
      Height = 28
      Caption = '② 四块版'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
      TabOrder = 1
      OnClick = btnPageClick
    end
    object btnP3: TButton
      Tag = 2
      Left = 254
      Top = 6
      Width = 110
      Height = 28
      Caption = '③ 印张云图'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
      TabOrder = 2
      OnClick = btnPageClick
    end
    object btnP4: TButton
      Tag = 3
      Left = 374
      Top = 6
      Width = 110
      Height = 28
      Caption = '④ 结论'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
      TabOrder = 3
      OnClick = btnPageClick
    end
    object lblStatus: TLabel
      Left = 504
      Top = 10
      Width = 840
      Height = 20
      Caption = '-'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -11
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
  end
  object pnlBody: TPanel
    Left = 0
    Top = 216
    Width = 1360
    Height = 684
    Align = alClient
    BevelOuter = bvNone
    Color = 1974824
    ParentBackground = False
    ParentColor = False
    TabOrder = 3
    object pnlP1: TPanel
      Left = 0
      Top = 0
      Width = 1360
      Height = 684
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      ParentBackground = False
      ParentColor = False
      TabOrder = 0
      object pbMain: TPaintBox
        Left = 12
        Top = 8
        Width = 1336
        Height = 596
        OnPaint = pbMainPaint
      end
      object lblNote1: TLabel
        Left = 14
        Top = 612
        Width = 1330
        Height = 20
        Caption = '外圈 = 公差边界，内圈 = 关注线；箭头是三块工作版的平均偏移方向'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
      end
    end
    object pnlP2: TPanel
      Left = 0
      Top = 0
      Width = 1360
      Height = 684
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      ParentBackground = False
      ParentColor = False
      TabOrder = 1
      Visible = False
      object sgColour: TStringGrid
        Left = 12
        Top = 8
        Width = 1336
        Height = 252
        ColCount = 7
        DefaultRowHeight = 30
        FixedCols = 0
        RowCount = 5
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
        TabOrder = 0
        OnDrawCell = sgColourDrawCell
      end
      object pbBars: TPaintBox
        Left = 12
        Top = 272
        Width = 1336
        Height = 360
        OnPaint = pbBarsPaint
      end
    end
    object pnlP3: TPanel
      Left = 0
      Top = 0
      Width = 1360
      Height = 684
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      ParentBackground = False
      ParentColor = False
      TabOrder = 2
      Visible = False
      object pbCloud: TPaintBox
        Left = 12
        Top = 8
        Width = 1336
        Height = 596
        OnPaint = pbCloudPaint
      end
      object lblNote3: TLabel
        Left = 14
        Top = 612
        Width = 1330
        Height = 20
        Caption = '96 个样本叠在一张图上：框内是合格的，框外每一颗都能对回张号'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
      end
    end
    object pnlP4: TPanel
      Left = 0
      Top = 0
      Width = 1360
      Height = 684
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      ParentBackground = False
      ParentColor = False
      TabOrder = 3
      Visible = False
      object memoConc: TMemo
        Left = 12
        Top = 8
        Width = 900
        Height = 556
        BorderStyle = bsNone
        Color = 2435633
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
        ReadOnly = True
        ScrollBars = ssVertical
        TabOrder = 0
      end
      object btnCsv: TButton
        Left = 12
        Top = 578
        Width = 190
        Height = 34
        Caption = '导出 CSV（每张印张）'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -13
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
        TabOrder = 1
        OnClick = btnCsvClick
      end
      object lblNote4: TLabel
        Left = 216
        Top = 586
        Width = 900
        Height = 22
        Caption = '导出的是每一张印张四个色的 Δx/Δy，可以按张号看爬版'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
      end
    end
  end
end
