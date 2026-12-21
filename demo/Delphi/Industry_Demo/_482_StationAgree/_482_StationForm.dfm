object BatchForm: TStationForm
  Left = 0
  Top = 0
  Caption = '482 StationAgree  双工位一致性'
  ClientHeight = 900
  ClientWidth = 1360
  Color = 1708302
  Font.Charset = DEFAULT_CHARSET
  Font.Color = 16445675
  Font.Height = -13
  Font.Name = 'Microsoft YaHei UI'
  Font.Style = []
  KeyPreview = True
  Position = poScreenCenter
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  OnKeyDown = FormKeyDown
  OnResize = FormResize
  PixelsPerInch = 96
  TextHeight = 17
  object pnlHead: TPanel
    Left = 0
    Top = 0
    Width = 1360
    Height = 96
    BevelOuter = bvNone
    Color = 1708302
    ParentBackground = False
    TabOrder = 0
    object lblTitle: TLabel
      Left = 20
      Top = 14
      Width = 520
      Height = 30
      Caption = '482  同一批 24 片：两个工位量的，到底是不是一回事'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = 11065536
      Font.Height = -22
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblSub: TLabel
      Left = 22
      Top = 52
      Width = 700
      Height = 20
      Caption = 'page 1 of 4'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = 12890275
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
  end
  object pnlKpi: TPanel
    Left = 0
    Top = 96
    Width = 1360
    Height = 84
    BevelOuter = bvNone
    Color = 1708302
    ParentBackground = False
    TabOrder = 1
    object lblK1Cap: TLabel
      Left = 16
      Top = 14
      Width = 150
      Height = 18
      Caption = 'found'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = 12890275
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object lblK1Val: TLabel
      Left = 16
      Top = 36
      Width = 150
      Height = 26
      Caption = '0 / 0'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = 16445675
      Font.Height = -19
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblK2Cap: TLabel
      Left = 285
      Top = 14
      Width = 150
      Height = 18
      Caption = 'max'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = 12890275
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object lblK2Val: TLabel
      Left = 285
      Top = 36
      Width = 150
      Height = 26
      Caption = '0 um'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = 11065536
      Font.Height = -19
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblK3Cap: TLabel
      Left = 554
      Top = 14
      Width = 150
      Height = 18
      Caption = 'false'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = 12890275
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object lblK3Val: TLabel
      Left = 554
      Top = 36
      Width = 150
      Height = 26
      Caption = '0'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = 11065536
      Font.Height = -19
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblK4Cap: TLabel
      Left = 823
      Top = 14
      Width = 150
      Height = 18
      Caption = 'density'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = 12890275
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object lblK4Val: TLabel
      Left = 823
      Top = 36
      Width = 150
      Height = 26
      Caption = '0 /m2'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = 11065536
      Font.Height = -19
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblK5Cap: TLabel
      Left = 1092
      Top = 14
      Width = 160
      Height = 18
      Caption = 'verdict / frame'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = 12890275
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object lblK5Val: TLabel
      Left = 1092
      Top = 36
      Width = 160
      Height = 26
      Caption = 'PASS  0 ms'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = 11065536
      Font.Height = -19
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
  end
  object pnlBody: TPanel
    Left = 0
    Top = 180
    Width = 1210
    Height = 656
    BevelOuter = bvNone
    Color = 1708302
    ParentBackground = False
    TabOrder = 2
    object pbContent: TPaintBox
      Left = 12
      Top = 12
      Width = 1186
      Height = 568
      OnPaint = pbContentPaint
    end
  end
  object pnlRail: TPanel
    Left = 1210
    Top = 180
    Width = 150
    Height = 656
    BevelOuter = bvNone
    Color = 2562325
    ParentBackground = False
    TabOrder = 3
    object lblRailCap: TLabel
      Left = 16
      Top = 12
      Width = 120
      Height = 18
      Caption = 'pages'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = 12890275
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object lstPages: TListBox
      Left = 10
      Top = 36
      Width = 130
      Height = 610
      Style = lbOwnerDrawFixed
      BorderStyle = bsNone
      Color = 2562325
      Font.Charset = DEFAULT_CHARSET
      Font.Color = 16445675
      Font.Height = -15
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ItemHeight = 40
      IntegralHeight = False
      ParentFont = False
      TabOrder = 0
      OnClick = lstPagesClick
      OnDrawItem = lstPagesDrawItem
    end
  end
  object pnlFoot: TPanel
    Left = 0
    Top = 836
    Width = 1360
    Height = 64
    BevelOuter = bvNone
    Color = 2562325
    ParentBackground = False
    TabOrder = 4
    object lblStatus: TLabel
      Left = 472
      Top = 22
      Width = 868
      Height = 18
      Caption = ''
      Font.Charset = DEFAULT_CHARSET
      Font.Color = 12890275
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object btnSavePage: TButton
      Left = 20
      Top = 15
      Width = 136
      Height = 34
      Caption = 'save page'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = 16445675
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
      TabOrder = 0
      OnClick = btnSavePageClick
    end
    object btnSaveAll: TButton
      Left = 164
      Top = 15
      Width = 136
      Height = 34
      Caption = 'save four'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = 16445675
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
      TabOrder = 1
      OnClick = btnSaveAllClick
    end
    object btnAbout: TButton
      Left = 308
      Top = 15
      Width = 144
      Height = 34
      Caption = 'about'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = 16445675
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
      TabOrder = 2
      OnClick = btnAboutClick
    end
  end
end
