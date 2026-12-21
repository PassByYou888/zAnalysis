object DyeForm: TDyeForm
  Left = 0
  Top = 0
  Caption = '364 染色车间 - 配方匹配'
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
      Caption = '364  染色车间 - 这张色卡该用哪个配方'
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
      Caption = '2000 张老订单：三个染料的用量，和它最后真的染出来的颜色。'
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
      Caption = 'Z.Industry.DyeMatch  手工重建'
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
      Caption = '三种染料 · 四种布 · 一条重染线'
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
      Caption = '年账单最低的路线'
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
      Caption = '平均色差'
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
      Caption = '要重染的比例'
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
      Caption = '每吨布摊到的染料成本'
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
      Caption = '点＝老订单的真实颜色；十字＝这次要打的 500 张单；右上角红虚线＝重染线'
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
      Caption = '导出配方'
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
