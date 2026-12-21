object AuditForm: TAuditForm
  Left = 0
  Top = 0
  Caption = '471 拧紧扭矩 - 三条判据抓假紧'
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
      Width = 820
      Height = 30
      Caption = '拧紧扭矩 · 三条判据抓假紧'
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
      Width = 1020
      Height = 18
      Caption = '72 颗法兰螺栓 · 目标 120±12 Nm · 转角 75..110 度 · 24 h 残余 ≥ 80%'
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
      Caption = 'PAGE 1 / 3'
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
      Caption = '471 torque audit'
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
        Font.Color = 4474623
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
        Caption = '不过判据的螺栓'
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
        Caption = '角度不够的'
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
        Caption = '24 h 后松弛的'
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
      Width = 140
      Height = 28
      Caption = '① 扭矩-转角'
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
      Left = 164
      Top = 6
      Width = 140
      Height = 28
      Caption = '② 不合格清单'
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
      Left = 314
      Top = 6
      Width = 120
      Height = 28
      Caption = '③ 结论'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
      TabOrder = 2
      OnClick = btnPageClick
    end
    object lblStatus: TLabel
      Left = 454
      Top = 10
      Width = 890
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
      object pbPlot: TPaintBox
        Left = 12
        Top = 8
        Width = 1336
        Height = 596
        OnPaint = pbPlotPaint
      end
      object lblNote1: TLabel
        Left = 14
        Top = 612
        Width = 1330
        Height = 20
        Caption = '每个点是一颗螺栓；绿框里是三条判据都过的，框外的每一颗都要有处理记录'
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
      object sgBad: TStringGrid
        Left = 12
        Top = 8
        Width = 1336
        Height = 372
        ColCount = 7
        DefaultRowHeight = 30
        FixedCols = 0
        RowCount = 11
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
        TabOrder = 0
        OnDrawCell = sgBadDrawCell
      end
      object pbCount: TPaintBox
        Left = 12
        Top = 392
        Width = 1336
        Height = 240
        OnPaint = pbCountPaint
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
        Caption = '导出 CSV（逐颗）'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -13
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
        TabOrder = 1
        OnClick = btnCsvClick
      end
      object lblNote3: TLabel
        Left = 216
        Top = 586
        Width = 900
        Height = 22
        Caption = '导出的是每一颗的扭矩、转角、残余和判据，可以直接贴到追溯记录里'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
      end
    end
  end
end
