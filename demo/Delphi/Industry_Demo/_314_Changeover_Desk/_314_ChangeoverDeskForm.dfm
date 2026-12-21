object ChangeoverDeskForm: TChangeoverDeskForm
  Left = 0
  Top = 0
  Caption = 'Changeover'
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
      Width = 760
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
        Width = 330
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
        Width = 330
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
        Width = 330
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
    object CardHours: TPanel
      Left = 0
      Top = 0
      Width = 500
      Height = 668
      Align = alLeft
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      TabOrder = 0
      object LblHoursTitle: TLabel
        Left = 14
        Top = 10
        Width = 240
        Height = 20
        Caption = 'Hours'
        Font.Charset = GB2312_CHARSET
        Font.Color = clWindowText
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object LblHoursTag: TLabel
        Left = 14
        Top = 32
        Width = 440
        Height = 17
        Caption = 'Tag'
        Font.Charset = GB2312_CHARSET
        Font.Color = clGray
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object PaintHours: TPaintBox
        Left = 0
        Top = 54
        Width = 500
        Height = 614
        Anchors = [akLeft, akTop, akRight, akBottom]
        OnPaint = PaintHoursPaint
      end
    end
    object CardBill: TPanel
      Left = 1060
      Top = 0
      Width = 300
      Height = 668
      Align = alRight
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      TabOrder = 1
      object LblBillTitle: TLabel
        Left = 14
        Top = 10
        Width = 200
        Height = 20
        Caption = 'Bill'
        Font.Charset = GB2312_CHARSET
        Font.Color = clWindowText
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object PaintBill: TPaintBox
        Left = 0
        Top = 40
        Width = 300
        Height = 628
        Anchors = [akLeft, akTop, akRight, akBottom]
        OnPaint = PaintBillPaint
      end
    end
    object CardCost: TPanel
      Left = 500
      Top = 0
      Width = 560
      Height = 668
      Align = alClient
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      TabOrder = 2
      object LblCostTitle: TLabel
        Left = 14
        Top = 10
        Width = 260
        Height = 20
        Caption = 'Cost'
        Font.Charset = GB2312_CHARSET
        Font.Color = clWindowText
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object PaintCost: TPaintBox
        Left = 0
        Top = 40
        Width = 560
        Height = 628
        Anchors = [akLeft, akTop, akRight, akBottom]
        OnPaint = PaintCostPaint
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
    object LblQtyCap: TLabel
      Left = 18
      Top = 20
      Width = 60
      Height = 18
      Caption = 'Qty'
      Font.Charset = GB2312_CHARSET
      Font.Color = clGray
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object LblSmedCap: TLabel
      Left = 300
      Top = 20
      Width = 60
      Height = 18
      Caption = 'Smed'
      Font.Charset = GB2312_CHARSET
      Font.Color = clGray
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object LblStatus: TLabel
      Left = 740
      Top = 20
      Width = 600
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
    object ComboQty: TComboBox
      Left = 80
      Top = 15
      Width = 200
      Height = 26
      Style = csDropDownList
      TabOrder = 0
      OnChange = ComboQtyChange
    end
    object ComboSmed: TComboBox
      Left = 364
      Top = 15
      Width = 176
      Height = 26
      Style = csDropDownList
      TabOrder = 1
      OnChange = ComboSmedChange
    end
    object BtnExport: TButton
      Left = 556
      Top = 13
      Width = 130
      Height = 30
      Caption = 'Export'
      TabOrder = 2
      OnClick = BtnExportClick
    end
    object BtnAbout: TButton
      Left = 694
      Top = 13
      Width = 72
      Height = 30
      Caption = 'About'
      TabOrder = 3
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
