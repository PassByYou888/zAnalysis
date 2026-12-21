object ShelfForm: TRealShelfForm
  Left = 0
  Top = 0
  Caption = '370 六张货架照片 - 五种读法'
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
      Caption = '370  六张门店货架照片，同六张图五种读法'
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
      Caption = '照片就是数据源 · 每张 4 层 x 10 面 = 240 个面位 · 五种阈值互相校准'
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
      Caption = 'Z.Industry.Shelf  手工重建 · 读照片'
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
      Caption = '6 张照片 · 240 面位 · 每面三组数'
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
      Caption = '一格 = 一个面位；越红 = 这个月空得越久；框起来的五格是重点'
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
