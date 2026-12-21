object OrderDeskForm: TOrderDeskForm
  Left = 0
  Top = 0
  Caption = 'Orders'
  ClientHeight = 900
  ClientWidth = 1360
  Color = clWhite
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -12
  Font.Name = 'Microsoft YaHei UI'
  Font.Style = []
  Position = poScreenCenter
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  OnResize = FormResize
  OnShow = FormShow
  PixelsPerInch = 96
  TextHeight = 17
  object PanelTop: TPanel
    Left = 0
    Top = 0
    Width = 1360
    Height = 66
    Align = alTop
    BevelOuter = bvNone
    TabOrder = 0
    object LblTitle: TLabel
      Left = 24
      Top = 8
      Width = 240
      Height = 30
      Caption = 'Title'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -27
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object LblSub: TLabel
      Left = 26
      Top = 42
      Width = 700
      Height = 16
      Caption = 'Sub'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clGray
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object BtnClose: TButton
      Left = 1266
      Top = 16
      Width = 76
      Height = 30
      Anchors = [akTop, akRight]
      Caption = 'X'
      TabOrder = 0
      OnClick = BtnCloseClick
    end
  end
  object PanelKpi: TPanel
    Left = 0
    Top = 66
    Width = 1360
    Height = 92
    Align = alTop
    BevelOuter = bvNone
    TabOrder = 1
    object Cell1: TPanel
      Left = 8
      Top = 8
      Width = 330
      Height = 76
      BevelOuter = bvNone
      TabOrder = 0
      object Cap1: TLabel
        Left = 12
        Top = 6
        Width = 120
        Height = 16
        Caption = 'Cap'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clGray
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object Val1: TLabel
        Left = 12
        Top = 22
        Width = 120
        Height = 26
        Caption = 'Val'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -24
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object Det1: TLabel
        Left = 12
        Top = 52
        Width = 250
        Height = 15
        Caption = 'Det'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clGray
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
    end
    object Cell2: TPanel
      Left = 346
      Top = 8
      Width = 330
      Height = 76
      BevelOuter = bvNone
      TabOrder = 1
      object Cap2: TLabel
        Left = 12
        Top = 6
        Width = 120
        Height = 16
        Caption = 'Cap'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clGray
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object Val2: TLabel
        Left = 12
        Top = 22
        Width = 120
        Height = 26
        Caption = 'Val'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -24
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object Det2: TLabel
        Left = 12
        Top = 52
        Width = 250
        Height = 15
        Caption = 'Det'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clGray
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
    end
    object Cell3: TPanel
      Left = 684
      Top = 8
      Width = 330
      Height = 76
      BevelOuter = bvNone
      TabOrder = 2
      object Cap3: TLabel
        Left = 12
        Top = 6
        Width = 120
        Height = 16
        Caption = 'Cap'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clGray
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object Val3: TLabel
        Left = 12
        Top = 22
        Width = 120
        Height = 26
        Caption = 'Val'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -24
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object Det3: TLabel
        Left = 12
        Top = 52
        Width = 250
        Height = 15
        Caption = 'Det'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clGray
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
    end
    object Cell4: TPanel
      Left = 1022
      Top = 8
      Width = 330
      Height = 76
      BevelOuter = bvNone
      TabOrder = 3
      object Cap4: TLabel
        Left = 12
        Top = 6
        Width = 120
        Height = 16
        Caption = 'Cap'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clGray
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object Val4: TLabel
        Left = 12
        Top = 22
        Width = 120
        Height = 26
        Caption = 'Val'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -24
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object Det4: TLabel
        Left = 12
        Top = 52
        Width = 250
        Height = 15
        Caption = 'Det'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clGray
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
    end
  end
  object PanelBody: TPanel
    Left = 0
    Top = 158
    Width = 1360
    Height = 678
    Align = alClient
    BevelOuter = bvNone
    TabOrder = 2
    object CardBook: TPanel
      Left = 0
      Top = 0
      Width = 870
      Height = 678
      Align = alLeft
      BevelOuter = bvNone
      TabOrder = 0
      object LblBookTitle: TLabel
        Left = 16
        Top = 10
        Width = 220
        Height = 20
        Caption = 'Book'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -16
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object LblBookTag: TLabel
        Left = 200
        Top = 15
        Width = 420
        Height = 15
        Caption = 'Tag'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clGray
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object PaintBook: TPaintBox
        AlignWithMargins = True
        Left = 2
        Top = 36
        Width = 866
        Height = 640
        Margins.Left = 2
        Margins.Top = 36
        Margins.Right = 2
        Margins.Bottom = 2
        Align = alClient
        OnPaint = PaintBookPaint
      end
    end
    object CardSide: TPanel
      Left = 870
      Top = 0
      Width = 490
      Height = 678
      Align = alClient
      BevelOuter = bvNone
      TabOrder = 1
      object LblSideTitle: TLabel
        Left = 16
        Top = 10
        Width = 240
        Height = 20
        Caption = 'Side'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -16
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object PaintSide: TPaintBox
        AlignWithMargins = True
        Left = 2
        Top = 34
        Width = 486
        Height = 642
        Margins.Left = 2
        Margins.Top = 34
        Margins.Right = 2
        Margins.Bottom = 2
        Align = alClient
        OnPaint = PaintSidePaint
      end
    end
  end
  object PanelBottom: TPanel
    Left = 0
    Top = 836
    Width = 1360
    Height = 64
    Align = alBottom
    BevelOuter = bvNone
    TabOrder = 3
    object LblFilterCap: TLabel
      Left = 16
      Top = 22
      Width = 60
      Height = 16
      Caption = 'Filter'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clGray
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object LblAimCap: TLabel
      Left = 196
      Top = 22
      Width = 60
      Height = 16
      Caption = 'Aim'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clGray
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object LblStatus: TLabel
      Left = 700
      Top = 22
      Width = 640
      Height = 16
      Anchors = [akLeft, akRight, akTop]
      Caption = 'Status'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clGray
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object ComboFilter: TComboBox
      Left = 76
      Top = 18
      Width = 108
      Height = 24
      Style = csDropDownList
      TabOrder = 0
      OnChange = ComboFilterChange
    end
    object ComboAim: TComboBox
      Left = 262
      Top = 18
      Width = 90
      Height = 24
      Style = csDropDownList
      TabOrder = 1
      OnChange = ComboAimChange
    end
    object BtnExport: TButton
      Left = 370
      Top = 15
      Width = 130
      Height = 30
      Caption = 'Export'
      TabOrder = 2
      OnClick = BtnExportClick
    end
    object BtnAbout: TButton
      Left = 510
      Top = 15
      Width = 84
      Height = 30
      Caption = 'About'
      TabOrder = 3
      OnClick = BtnAboutClick
    end
  end
  object TimerResize: TTimer
    Interval = 120
    OnTimer = TimerResizeTimer
    Left = 40
    Top = 8
  end
end
