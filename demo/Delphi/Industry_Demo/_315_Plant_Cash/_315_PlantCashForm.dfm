object PlantCashForm: TPlantCashForm
  Left = 0
  Top = 0
  Caption = 'Cash'
  ClientHeight = 900
  ClientWidth = 1360
  Color = clWhite
  Font.Charset = GB2312_CHARSET
  Font.Color = clWindowText
  Font.Height = -13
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
    Height = 74
    Align = alTop
    BevelOuter = bvNone
    Color = clWhite
    ParentBackground = False
    TabOrder = 0
    object LblTitle: TLabel
      Left = 24
      Top = 12
      Width = 160
      Height = 32
      Caption = 'Title'
      Font.Charset = GB2312_CHARSET
      Font.Color = clWindowText
      Font.Height = -24
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object LblSub: TLabel
      Left = 24
      Top = 48
      Width = 700
      Height = 18
      Caption = 'Sub'
      Font.Charset = GB2312_CHARSET
      Font.Color = clGray
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object BtnClose: TButton
      Left = 1256
      Top = 18
      Width = 80
      Height = 34
      Anchors = [akTop, akRight]
      Caption = 'Close'
      TabOrder = 0
      OnClick = BtnCloseClick
    end
  end
  object PanelKpi: TPanel
    Left = 0
    Top = 74
    Width = 1360
    Height = 100
    Align = alTop
    BevelOuter = bvNone
    Color = clWhite
    ParentBackground = False
    TabOrder = 1
    object Cell1: TPanel
      Left = 8
      Top = 6
      Width = 440
      Height = 88
      Align = alLeft
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      TabOrder = 0
      object Cap1: TLabel
        Left = 18
        Top = 8
        Width = 60
        Height = 18
        Caption = 'Cap'
        Font.Charset = GB2312_CHARSET
        Font.Color = clGray
        Font.Height = -13
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object Val1: TLabel
        Left = 16
        Top = 26
        Width = 120
        Height = 38
        Caption = 'Val'
        Font.Charset = GB2312_CHARSET
        Font.Color = clWindowText
        Font.Height = -28
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object Det1: TLabel
        Left = 18
        Top = 66
        Width = 340
        Height = 17
        Caption = 'Det'
        Font.Charset = GB2312_CHARSET
        Font.Color = clGray
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
    end
    object Cell2: TPanel
      Left = 448
      Top = 6
      Width = 440
      Height = 88
      Align = alLeft
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      TabOrder = 1
      object Cap2: TLabel
        Left = 18
        Top = 8
        Width = 60
        Height = 18
        Caption = 'Cap'
        Font.Charset = GB2312_CHARSET
        Font.Color = clGray
        Font.Height = -13
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object Val2: TLabel
        Left = 16
        Top = 26
        Width = 120
        Height = 38
        Caption = 'Val'
        Font.Charset = GB2312_CHARSET
        Font.Color = clWindowText
        Font.Height = -28
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object Det2: TLabel
        Left = 18
        Top = 66
        Width = 340
        Height = 17
        Caption = 'Det'
        Font.Charset = GB2312_CHARSET
        Font.Color = clGray
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
    end
    object Cell3: TPanel
      Left = 888
      Top = 6
      Width = 464
      Height = 88
      Align = alClient
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      TabOrder = 2
      object Cap3: TLabel
        Left = 18
        Top = 8
        Width = 60
        Height = 18
        Caption = 'Cap'
        Font.Charset = GB2312_CHARSET
        Font.Color = clGray
        Font.Height = -13
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object Val3: TLabel
        Left = 16
        Top = 26
        Width = 120
        Height = 38
        Caption = 'Val'
        Font.Charset = GB2312_CHARSET
        Font.Color = clWindowText
        Font.Height = -28
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object Det3: TLabel
        Left = 18
        Top = 66
        Width = 340
        Height = 17
        Caption = 'Det'
        Font.Charset = GB2312_CHARSET
        Font.Color = clGray
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
    end
  end
  object PanelBody: TPanel
    Left = 0
    Top = 174
    Width = 1360
    Height = 668
    Align = alClient
    BevelOuter = bvNone
    Color = clWhite
    ParentBackground = False
    TabOrder = 2
    object CardCash: TPanel
      Left = 0
      Top = 0
      Width = 860
      Height = 668
      Align = alLeft
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      TabOrder = 0
      object LblCashTitle: TLabel
        Left = 16
        Top = 10
        Width = 340
        Height = 20
        Caption = 'Cash'
        Font.Charset = GB2312_CHARSET
        Font.Color = clWindowText
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object LblCashTag: TLabel
        Left = 16
        Top = 32
        Width = 620
        Height = 17
        Caption = 'Tag'
        Font.Charset = GB2312_CHARSET
        Font.Color = clGray
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object PaintCash: TPaintBox
        Left = 0
        Top = 54
        Width = 860
        Height = 614
        Anchors = [akLeft, akTop, akRight, akBottom]
        OnPaint = PaintCashPaint
      end
    end
    object CardTable: TPanel
      Left = 860
      Top = 0
      Width = 500
      Height = 668
      Align = alClient
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      TabOrder = 1
      object LblTableTitle: TLabel
        Left = 16
        Top = 10
        Width = 200
        Height = 20
        Caption = 'Table'
        Font.Charset = GB2312_CHARSET
        Font.Color = clWindowText
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object PaintTable: TPaintBox
        Left = 0
        Top = 44
        Width = 500
        Height = 624
        Anchors = [akLeft, akTop, akRight, akBottom]
        OnPaint = PaintTablePaint
      end
    end
  end
  object PanelBottom: TPanel
    Left = 0
    Top = 842
    Width = 1360
    Height = 58
    Align = alBottom
    BevelOuter = bvNone
    Color = clWhite
    ParentBackground = False
    TabOrder = 3
    object LblHorizonCap: TLabel
      Left = 18
      Top = 20
      Width = 80
      Height = 18
      Caption = 'Horizon'
      Font.Charset = GB2312_CHARSET
      Font.Color = clGray
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object LblStatus: TLabel
      Left = 640
      Top = 20
      Width = 700
      Height = 17
      Anchors = [akLeft, akTop, akRight]
      AutoSize = False
      Caption = 'Status'
      Font.Charset = GB2312_CHARSET
      Font.Color = clGray
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object ComboHorizon: TComboBox
      Left = 110
      Top = 15
      Width = 130
      Height = 26
      Style = csDropDownList
      TabOrder = 0
      OnChange = ComboHorizonChange
    end
    object BtnExport: TButton
      Left = 268
      Top = 13
      Width = 150
      Height = 30
      Caption = 'Export'
      TabOrder = 1
      OnClick = BtnExportClick
    end
    object BtnAbout: TButton
      Left = 432
      Top = 13
      Width = 72
      Height = 30
      Caption = 'About'
      TabOrder = 2
      OnClick = BtnAboutClick
    end
  end
  object TimerResize: TTimer
    Interval = 80
    OnTimer = TimerResizeTimer
    Left = 1320
    Top = 8
  end
end
