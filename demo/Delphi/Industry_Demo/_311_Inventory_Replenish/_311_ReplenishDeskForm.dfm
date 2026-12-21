object ReplenishDeskForm: TReplenishDeskForm
  Left = 0
  Top = 0
  Caption = 'Replenish'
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
      Width = 200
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
      Width = 600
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
    Height = 104
    Align = alTop
    BevelOuter = bvNone
    Color = clWhite
    ParentBackground = False
    TabOrder = 1
    object Cell1: TPanel
      Left = 8
      Top = 6
      Width = 440
      Height = 92
      Align = alLeft
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      TabOrder = 0
      object Cap1: TLabel
        Left = 18
        Top = 10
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
        Top = 30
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
        Top = 70
        Width = 300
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
      Height = 92
      Align = alLeft
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      TabOrder = 1
      object Cap2: TLabel
        Left = 18
        Top = 10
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
        Top = 30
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
        Top = 70
        Width = 300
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
      Height = 92
      Align = alClient
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      TabOrder = 2
      object Cap3: TLabel
        Left = 18
        Top = 10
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
        Top = 30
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
        Top = 70
        Width = 300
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
    Top = 178
    Width = 1360
    Height = 664
    Align = alClient
    BevelOuter = bvNone
    Color = clWhite
    ParentBackground = False
    TabOrder = 2
    object CardBill: TPanel
      Left = 1056
      Top = 0
      Width = 304
      Height = 664
      Align = alRight
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      TabOrder = 0
      object LblBillTitle: TLabel
        Left = 14
        Top = 12
        Width = 120
        Height = 20
        Caption = 'Bill'
        Font.Charset = GB2312_CHARSET
        Font.Color = clWhite
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object PaintBill: TPaintBox
        Left = 0
        Top = 40
        Width = 304
        Height = 624
        Anchors = [akLeft, akTop, akRight, akBottom]
        OnPaint = PaintBillPaint
      end
    end
    object CardQty: TPanel
      Left = 0
      Top = 0
      Width = 560
      Height = 664
      Align = alLeft
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      TabOrder = 1
      object LblQtyTitle: TLabel
        Left = 14
        Top = 12
        Width = 160
        Height = 20
        Caption = 'Qty'
        Font.Charset = GB2312_CHARSET
        Font.Color = clWhite
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object LblQtyTag: TLabel
        Left = 14
        Top = 34
        Width = 300
        Height = 17
        Caption = 'Tag'
        Font.Charset = GB2312_CHARSET
        Font.Color = clSilver
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object PaintQty: TPaintBox
        Left = 0
        Top = 56
        Width = 560
        Height = 608
        Anchors = [akLeft, akTop, akRight, akBottom]
        OnPaint = PaintQtyPaint
      end
    end
    object CardService: TPanel
      Left = 560
      Top = 0
      Width = 496
      Height = 664
      Align = alClient
      BevelOuter = bvNone
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      TabOrder = 2
      object LblSvcTitle: TLabel
        Left = 14
        Top = 12
        Width = 180
        Height = 20
        Caption = 'Svc'
        Font.Charset = GB2312_CHARSET
        Font.Color = clWhite
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object PaintSvc: TPaintBox
        Left = 0
        Top = 40
        Width = 496
        Height = 624
        Anchors = [akLeft, akTop, akRight, akBottom]
        OnPaint = PaintSvcPaint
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
    object LblSvcCap: TLabel
      Left = 18
      Top = 20
      Width = 60
      Height = 18
      Caption = 'Svc'
      Font.Charset = GB2312_CHARSET
      Font.Color = clGray
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object LblQtyCap: TLabel
      Left = 246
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
    object LblStatus: TLabel
      Left = 756
      Top = 20
      Width = 580
      Height = 18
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
    object ComboSvc: TComboBox
      Left = 86
      Top = 15
      Width = 144
      Height = 26
      Style = csDropDownList
      TabOrder = 0
      OnChange = ComboSvcChange
    end
    object ComboQty: TComboBox
      Left = 314
      Top = 15
      Width = 200
      Height = 26
      Style = csDropDownList
      TabOrder = 1
      OnChange = ComboQtyChange
    end
    object BtnExport: TButton
      Left = 526
      Top = 13
      Width = 120
      Height = 30
      Caption = 'Export'
      TabOrder = 2
      OnClick = BtnExportClick
    end
    object BtnAbout: TButton
      Left = 654
      Top = 13
      Width = 80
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
