object ColdForm: TColdForm
  Left = 0
  Top = 0
  Caption = '367 冷链药品 - 温度偏离'
  ClientHeight = 900
  ClientWidth = 1360
  Color = 7876384
  DoubleBuffered = True
  Font.Charset = GB2312_CHARSET
  Font.Color = clWhite
  Font.Height = -13
  Font.Name = 'Microsoft YaHei UI'
  Font.Style = []
  Position = poScreenCenter
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  OnResize = FormResize
  TextHeight = 17
  object pnlTop: TPanel
    Left = 0
    Top = 0
    Width = 1360
    Height = 78
    Align = alTop
    BevelOuter = bvNone
    Color = 1451046
    ParentBackground = False
    ParentColor = False
    TabOrder = 0
    object lblTitle: TLabel
      Left = 24
      Top = 14
      Width = 420
      Height = 28
      Caption = '367  冷链药柜 - 这一柜药还能不能放行'
      Font.Charset = GB2312_CHARSET
      Font.Color = clWhite
      Font.Height = -21
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblSub: TLabel
      Left = 26
      Top = 48
      Width = 780
      Height = 17
      Caption = '八个冷藏柜、九十天、每半小时一个温度点：判废一次三万五，放行错了十二万。'
      Font.Charset = GB2312_CHARSET
      Font.Color = 11184895
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
    object lblBrand: TLabel
      Left = 1140
      Top = 20
      Width = 196
      Height = 17
      Alignment = taRightJustify
      Caption = 'Z.Industry.ColdChain  手工重建'
      Font.Charset = GB2312_CHARSET
      Font.Color = 6710886
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
    object lblBrand2: TLabel
      Left = 1140
      Top = 44
      Width = 196
      Height = 17
      Alignment = taRightJustify
      Caption = '8 个柜 · 90 天 · 2-8 ℃ · 判废 35000 元'
      Font.Charset = GB2312_CHARSET
      Font.Color = 6710886
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
  end
  object pnlKpi: TPanel
    Left = 0
    Top = 78
    Width = 1360
    Height = 96
    Align = alTop
    BevelOuter = bvNone
    Color = 7876384
    ParentBackground = False
    ParentColor = False
    TabOrder = 1
    object k1: TLabel
      Left = 26
      Top = 14
      Width = 300
      Height = 17
      Caption = '年账单最低的判定'
      Font.Charset = GB2312_CHARSET
      Font.Color = 6710886
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
    object k1v: TLabel
      Left = 26
      Top = 34
      Width = 300
      Height = 40
      Caption = '--'
      Font.Charset = GB2312_CHARSET
      Font.Color = clWhite
      Font.Height = -27
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object k2: TLabel
      Left = 366
      Top = 14
      Width = 300
      Height = 17
      Caption = '平均提前多少米发现'
      Font.Charset = GB2312_CHARSET
      Font.Color = 6710886
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
    object k2v: TLabel
      Left = 366
      Top = 34
      Width = 300
      Height = 40
      Caption = '--'
      Font.Charset = GB2312_CHARSET
      Font.Color = 8438015
      Font.Height = -27
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object k3: TLabel
      Left = 706
      Top = 14
      Width = 300
      Height = 17
      Caption = '一卷里误停几次'
      Font.Charset = GB2312_CHARSET
      Font.Color = 6710886
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
    object k3v: TLabel
      Left = 706
      Top = 34
      Width = 300
      Height = 40
      Caption = '--'
      Font.Charset = GB2312_CHARSET
      Font.Color = 16744192
      Font.Height = -27
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object k4: TLabel
      Left = 1046
      Top = 14
      Width = 300
      Height = 17
      Caption = '一年判废加召回'
      Font.Charset = GB2312_CHARSET
      Font.Color = 6710886
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
    object k4v: TLabel
      Left = 1046
      Top = 34
      Width = 300
      Height = 40
      Caption = '--'
      Font.Charset = GB2312_CHARSET
      Font.Color = 11184895
      Font.Height = -27
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
  end
  object pnlBottom: TPanel
    Left = 0
    Top = 858
    Width = 1360
    Height = 42
    Align = alBottom
    BevelOuter = bvNone
    Color = 1451046
    ParentBackground = False
    ParentColor = False
    TabOrder = 2
    object lblHint: TLabel
      Left = 26
      Top = 12
      Width = 620
      Height = 17
      Caption = '点 = 一个读数；竖条 = 一天里最热的那一格；红点 = 这一段真的把药煮坏了'
      Font.Charset = GB2312_CHARSET
      Font.Color = 11184895
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
    object btnExport: TButton
      Left = 1090
      Top = 8
      Width = 110
      Height = 26
      Caption = '导出判定'
      TabOrder = 0
      OnClick = btnExportClick
    end
    object btnAbout: TButton
      Left = 1210
      Top = 8
      Width = 120
      Height = 26
      Caption = '这个演示讲什么'
      TabOrder = 1
      OnClick = btnAboutClick
    end
  end
  object pnlLeft: TPanel
    Left = 0
    Top = 174
    Width = 664
    Height = 684
    Align = alLeft
    BevelOuter = bvNone
    Color = 723723
    ParentBackground = False
    ParentColor = False
    Padding.Left = 12
    Padding.Top = 12
    Padding.Right = 6
    Padding.Bottom = 12
    TabOrder = 3
    object pbLeft: TPaintBox
      Left = 12
      Top = 12
      Width = 646
      Height = 660
      Align = alClient
      OnPaint = pbLeftPaint
    end
  end
  object pnlRight: TPanel
    Left = 664
    Top = 174
    Width = 696
    Height = 684
    Align = alClient
    BevelOuter = bvNone
    Color = 723723
    ParentBackground = False
    ParentColor = False
    Padding.Left = 6
    Padding.Top = 12
    Padding.Right = 12
    Padding.Bottom = 12
    TabOrder = 4
    object pbRight: TPaintBox
      Left = 6
      Top = 12
      Width = 678
      Height = 660
      Align = alClient
      OnPaint = pbRightPaint
    end
  end
end
