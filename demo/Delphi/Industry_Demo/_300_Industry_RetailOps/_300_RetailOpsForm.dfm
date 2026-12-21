object RetailOpsForm: TRetailOpsForm
  Left = 110
  Top = 50
  Caption = '300 '#34892#19994#38646#21806#36816#33829' '#8212' '#21697#31867' / '#34917#36135' / '#23450#20215
  ClientHeight = 900
  ClientWidth = 1300
  Color = 15922165
  Constraints.MinHeight = 760
  Constraints.MinWidth = 1120
  Font.Charset = GB2312_CHARSET
  Font.Color = clWindowText
  Font.Height = -16
  Font.Name = 'Microsoft YaHei UI'
  Font.Style = []
  Position = poScreenCenter
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  OnResize = FormResize
  OnShow = FormShow
  TextHeight = 21
  object PanelTop: TPanel
    Left = 0
    Top = 0
    Width = 1300
    Height = 72
    Align = alTop
    BevelOuter = bvNone
    Color = clWhite
    ParentBackground = False
    ParentColor = False
    TabOrder = 0
    object LblTitle: TLabel
      Left = 16
      Top = 10
      Width = 330
      Height = 32
      Caption = #38646#21806#36816#33829#21488
      Font.Charset = GB2312_CHARSET
      Font.Color = 2105376
      Font.Height = -27
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object LblSubtitle: TLabel
      Left = 18
      Top = 44
      Width = 900
      Height = 21
      Caption = '300 '#183' '#21697#31867#31649#29702' '#183' 60 '#20010' SKU / 120 '#26399#38388#27463#38656#27714' / '#21452#23545#25968#20215#26684#24377#24615' '#183' '#19968#19979#21320#35201#31572#22235#20010#38382#39064#65292#27599#20010#37117#26159#21644#20379#24212#21830#30340#25968#23383#36777#35770
      Font.Charset = GB2312_CHARSET
      Font.Color = 7368816
      Font.Height = -16
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object BtnClose: TButton
      Left = 1196
      Top = 20
      Width = 88
      Height = 32
      Anchors = [akTop, akRight]
      Caption = #20851#38381
      TabOrder = 0
      OnClick = BtnCloseClick
    end
  end
  object PanelKpi: TPanel
    Left = 0
    Top = 72
    Width = 1300
    Height = 108
    Align = alTop
    BevelOuter = bvNone
    Color = 15922165
    ParentBackground = False
    ParentColor = False
    TabOrder = 1
    object GridKpi: TGridPanel
      Left = 4
      Top = 4
      Width = 1292
      Height = 100
      Align = alClient
      BevelOuter = bvNone
      Color = 15922165
      ColumnCollection = <
        item
          Value = 25.000000000000000000
        end
        item
          Value = 25.000000000000000000
        end
        item
          Value = 25.000000000000000000
        end
        item
          Value = 25.000000000000000000
        end>
      ControlCollection = <
        item
          Column = 0
          Control = Cell1
          Row = 0
        end
        item
          Column = 1
          Control = Cell2
          Row = 0
        end
        item
          Column = 2
          Control = Cell3
          Row = 0
        end
        item
          Column = 3
          Control = Cell4
          Row = 0
        end>
      ParentBackground = False
      ParentColor = False
      RowCollection = <
        item
          Value = 100.000000000000000000
        end>
      TabOrder = 0
      object Cell1: TPanel
        Left = 0
        Top = 0
        Width = 323
        Height = 100
        AlignWithMargins = True
        Margins.Left = 4
        Margins.Top = 4
        Margins.Right = 4
        Margins.Bottom = 4
        Align = alClient
        BevelOuter = bvNone
        Color = clWhite
        ParentBackground = False
        ParentColor = False
        TabOrder = 0
        object Cap1: TLabel
          Left = 14
          Top = 10
          Width = 140
          Height = 20
          Caption = #21069' 20% SKU '#33829#25910#21344#27604
          Font.Charset = GB2312_CHARSET
          Font.Color = 7368816
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object Val1: TLabel
          Left = 14
          Top = 30
          Width = 150
          Height = 38
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 2105376
          Font.Height = -32
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object Det1: TLabel
          Left = 14
          Top = 70
          Width = 295
          Height = 20
          Anchors = [akLeft, akTop, akRight]
          AutoSize = False
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 8421504
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
      end
      object Cell2: TPanel
        Left = 323
        Top = 0
        Width = 323
        Height = 100
        AlignWithMargins = True
        Margins.Left = 4
        Margins.Top = 4
        Margins.Right = 4
        Margins.Bottom = 4
        Align = alClient
        BevelOuter = bvNone
        Color = clWhite
        ParentBackground = False
        ParentColor = False
        TabOrder = 1
        object Cap2: TLabel
          Left = 14
          Top = 10
          Width = 80
          Height = 20
          Caption = #26399#22343#38656#27714
          Font.Charset = GB2312_CHARSET
          Font.Color = 7368816
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object Val2: TLabel
          Left = 14
          Top = 30
          Width = 150
          Height = 38
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 2105376
          Font.Height = -32
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object Det2: TLabel
          Left = 14
          Top = 70
          Width = 295
          Height = 20
          Anchors = [akLeft, akTop, akRight]
          AutoSize = False
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 8421504
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
      end
      object Cell3: TPanel
        Left = 646
        Top = 0
        Width = 323
        Height = 100
        AlignWithMargins = True
        Margins.Left = 4
        Margins.Top = 4
        Margins.Right = 4
        Margins.Bottom = 4
        Align = alClient
        BevelOuter = bvNone
        Color = clWhite
        ParentBackground = False
        ParentColor = False
        TabOrder = 2
        object Cap3: TLabel
          Left = 14
          Top = 10
          Width = 130
          Height = 20
          Caption = #32463#27982#25209#37327' EOQ'
          Font.Charset = GB2312_CHARSET
          Font.Color = 7368816
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object Val3: TLabel
          Left = 14
          Top = 30
          Width = 150
          Height = 38
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 2105376
          Font.Height = -32
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object Det3: TLabel
          Left = 14
          Top = 70
          Width = 295
          Height = 20
          Anchors = [akLeft, akTop, akRight]
          AutoSize = False
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 8421504
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
      end
      object Cell4: TPanel
        Left = 969
        Top = 0
        Width = 323
        Height = 100
        AlignWithMargins = True
        Margins.Left = 4
        Margins.Top = 4
        Margins.Right = 4
        Margins.Bottom = 4
        Align = alClient
        BevelOuter = bvNone
        Color = clWhite
        ParentBackground = False
        ParentColor = False
        TabOrder = 3
        object Cap4: TLabel
          Left = 14
          Top = 10
          Width = 120
          Height = 20
          Caption = #31726#31568#20851#32852#24230
          Font.Charset = GB2312_CHARSET
          Font.Color = 7368816
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object Val4: TLabel
          Left = 14
          Top = 30
          Width = 150
          Height = 38
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 2105376
          Font.Height = -32
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object Det4: TLabel
          Left = 14
          Top = 70
          Width = 295
          Height = 20
          Anchors = [akLeft, akTop, akRight]
          AutoSize = False
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 8421504
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
      end
    end
  end
  object PanelBody: TPanel
    Left = 0
    Top = 180
    Width = 1300
    Height = 662
    Align = alClient
    BevelOuter = bvNone
    Color = 15922165
    ParentBackground = False
    ParentColor = False
    TabOrder = 2
    object PanelCharts: TPanel
      Left = 0
      Top = 0
      Width = 1300
      Height = 392
      Align = alTop
      BevelOuter = bvNone
      Color = 15922165
      ParentBackground = False
      ParentColor = False
      TabOrder = 0
      object PanelABC: TPanel
        Left = 0
        Top = 0
        Width = 433
        Height = 392
        Align = alLeft
        BevelOuter = bvNone
        Color = 2562837
        ParentBackground = False
        ParentColor = False
        TabOrder = 0
        object LblABCTitle: TLabel
          Left = 12
          Top = 8
          Width = 190
          Height = 22
          Caption = #33829#25910#38598#20013#24230' / '#24085#32047#25176
          Font.Charset = GB2312_CHARSET
          Font.Color = 15724527
          Font.Height = -17
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblABCStat: TLabel
          Left = 12
          Top = 34
          Width = 405
          Height = 20
          Anchors = [akLeft, akTop, akRight]
          AutoSize = False
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 12829635
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object PaintABC: TPaintBox
          Left = 8
          Top = 58
          Width = 417
          Height = 326
          Anchors = [akLeft, akTop, akRight, akBottom]
          OnPaint = PaintABCPaint
        end
      end
      object PanelDemand: TPanel
        Left = 433
        Top = 0
        Width = 433
        Height = 392
        Align = alLeft
        BevelOuter = bvNone
        Color = 2562837
        ParentBackground = False
        ParentColor = False
        TabOrder = 1
        object LblDemandTitle: TLabel
          Left = 12
          Top = 8
          Width = 200
          Height = 22
          Caption = #38388#27463#38656#27714' / SBA'
          Font.Charset = GB2312_CHARSET
          Font.Color = 15724527
          Font.Height = -17
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblDemandStat: TLabel
          Left = 12
          Top = 34
          Width = 405
          Height = 20
          Anchors = [akLeft, akTop, akRight]
          AutoSize = False
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 12829635
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object PaintDemand: TPaintBox
          Left = 8
          Top = 58
          Width = 417
          Height = 326
          Anchors = [akLeft, akTop, akRight, akBottom]
          OnPaint = PaintDemandPaint
        end
      end
      object PanelPrice: TPanel
        Left = 866
        Top = 0
        Width = 434
        Height = 392
        Align = alClient
        BevelOuter = bvNone
        Color = 2562837
        ParentBackground = False
        ParentColor = False
        TabOrder = 2
        object LblPriceTitle: TLabel
          Left = 12
          Top = 8
          Width = 180
          Height = 22
          Caption = #23450#20215' / '#21033#28070#26354#32447
          Font.Charset = GB2312_CHARSET
          Font.Color = 15724527
          Font.Height = -17
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblPriceStat: TLabel
          Left = 12
          Top = 34
          Width = 405
          Height = 20
          Anchors = [akLeft, akTop, akRight]
          AutoSize = False
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 12829635
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object PaintPrice: TPaintBox
          Left = 8
          Top = 58
          Width = 418
          Height = 326
          Anchors = [akLeft, akTop, akRight, akBottom]
          OnPaint = PaintPricePaint
        end
      end
    end
    object PanelLower: TPanel
      Left = 0
      Top = 392
      Width = 1300
      Height = 270
      Align = alClient
      BevelOuter = bvNone
      Color = 15922165
      ParentBackground = False
      ParentColor = False
      TabOrder = 1
      object PanelMemo: TPanel
        Left = 0
        Top = 0
        Width = 600
        Height = 270
        Align = alLeft
        BevelOuter = bvNone
        Color = clWhite
        ParentBackground = False
        ParentColor = False
        TabOrder = 0
        object LblMemoTitle: TLabel
          Left = 14
          Top = 8
          Width = 260
          Height = 24
          Caption = #22235#20010#38382#39064#65292#22235#26465#20844#24335
          Font.Charset = GB2312_CHARSET
          Font.Color = 2105376
          Font.Height = -19
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object MemoInfo: TMemo
          Left = 14
          Top = 38
          Width = 572
          Height = 222
          Anchors = [akLeft, akTop, akRight, akBottom]
          BorderStyle = bsNone
          Color = clWhite
          Font.Charset = GB2312_CHARSET
          Font.Color = 3355443
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          Lines.Strings = (
            '--')
          ParentFont = False
          ReadOnly = True
          ScrollBars = ssVertical
          TabOrder = 0
        end
      end
      object PanelList: TPanel
        Left = 600
        Top = 0
        Width = 700
        Height = 270
        Align = alClient
        BevelOuter = bvNone
        Color = clWhite
        ParentBackground = False
        ParentColor = False
        TabOrder = 1
        object LblListTitle: TLabel
          Left = 14
          Top = 8
          Width = 220
          Height = 24
          Caption = 'SKU '#27036#21333' / '#24180#33829#25910#38477#24207
          Font.Charset = GB2312_CHARSET
          Font.Color = 2105376
          Font.Height = -19
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblListNote: TLabel
          Left = 300
          Top = 12
          Width = 386
          Height = 20
          Anchors = [akLeft, akTop, akRight]
          AutoSize = False
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 7368816
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object GridSku: TStringGrid
          Left = 14
          Top = 40
          Width = 672
          Height = 220
          Anchors = [akLeft, akTop, akRight, akBottom]
          ColCount = 5
          DefaultRowHeight = 20
          FixedCols = 0
          RowCount = 2
          Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goRangeSelect, goColSizing]
          TabOrder = 0
        end
      end
    end
  end
  object PanelBottom: TPanel
    Left = 0
    Top = 842
    Width = 1300
    Height = 58
    Align = alBottom
    BevelOuter = bvNone
    Color = clWhite
    ParentBackground = False
    ParentColor = False
    TabOrder = 3
    object BtnReplay: TButton
      Left = 16
      Top = 13
      Width = 130
      Height = 32
      Caption = #25442#19968#25209#25968#25454
      TabOrder = 0
      OnClick = BtnReplayClick
    end
    object BtnExportSku: TButton
      Left = 158
      Top = 13
      Width = 140
      Height = 32
      Caption = #23548#20986' SKU CSV'
      TabOrder = 1
      OnClick = BtnExportSkuClick
    end
    object BtnAbout: TButton
      Left = 310
      Top = 13
      Width = 88
      Height = 32
      Caption = #20851#20110
      TabOrder = 2
      OnClick = BtnAboutClick
    end
    object LblStatus: TLabel
      Left = 414
      Top = 19
      Width = 866
      Height = 20
      Anchors = [akLeft, akTop, akRight]
      AutoSize = False
      Caption = '--'
      EllipsisPosition = epEndEllipsis
      Font.Charset = GB2312_CHARSET
      Font.Color = 7368816
      Font.Height = -15
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
  end
  object TimerResize: TTimer
    Enabled = False
    Interval = 80
    OnTimer = TimerResizeTimer
    Left = 8
    Top = 8
  end
end
