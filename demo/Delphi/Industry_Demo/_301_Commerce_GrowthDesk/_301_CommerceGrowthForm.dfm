object CommerceGrowthForm: TCommerceGrowthForm
  Left = 100
  Top = 45
  Caption = '301 '#30005#21830#22686#38271#21488' '#8212' '#28431#26007' / GMV '#25286#35299' / A-B'
  ClientHeight = 900
  ClientWidth = 1340
  Color = 15922165
  Constraints.MinHeight = 760
  Constraints.MinWidth = 1160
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
    Width = 1340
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
      Width = 300
      Height = 32
      Caption = #30005#21830#22686#38271#21488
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
      Width = 940
      Height = 21
      Caption = '301 '#183' '#30005#21830' '#183' '#22235#21313#19975#27425#20250#35805' / '#20061#21315#21333' / '#19968#20221' CRM '#21517#21333' '#183' '#27969#37327#20080#26469#20102#65292#36716#21270#21364#36864#20102#65306#22686#38271#30340#19977#20010#26464#26438#35201#20998#24320#30475
      Font.Charset = GB2312_CHARSET
      Font.Color = 7368816
      Font.Height = -16
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object BtnClose: TButton
      Left = 1236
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
    Width = 1340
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
      Width = 1332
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
        Width = 333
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
          Width = 50
          Height = 20
          Caption = 'GMV'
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
          Width = 305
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
        Left = 333
        Top = 0
        Width = 333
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
          Width = 60
          Height = 20
          Caption = #36716#21270#29575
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
          Width = 305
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
        Left = 666
        Top = 0
        Width = 333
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
          Width = 60
          Height = 20
          Caption = #23458#21333#20215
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
          Width = 305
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
        Left = 999
        Top = 0
        Width = 333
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
          Width = 80
          Height = 20
          Caption = 'LTV / CAC'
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
          Width = 305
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
    Width = 1340
    Height = 662
    Align = alClient
    BevelOuter = bvNone
    Color = 15922165
    ParentBackground = False
    ParentColor = False
    TabOrder = 2
    object PanelFunnel: TPanel
      Left = 0
      Top = 0
      Width = 430
      Height = 662
      Align = alLeft
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      ParentColor = False
      TabOrder = 0
      object LblFunnelTitle: TLabel
        Left = 16
        Top = 10
        Width = 210
        Height = 26
        Caption = #36716#21270#28431#26007' / '#20840#24180#20061#21315#21333
        Font.Charset = GB2312_CHARSET
        Font.Color = 2105376
        Font.Height = -21
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object LblFunnelStat: TLabel
        Left = 16
        Top = 42
        Width = 396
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
      object LblStep1: TLabel
        Left = 16
        Top = 76
        Width = 250
        Height = 20
        Caption = '--'
        Font.Charset = GB2312_CHARSET
        Font.Color = 3355443
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object LblStepVal1: TLabel
        Left = 250
        Top = 76
        Width = 162
        Height = 20
        Anchors = [akTop, akRight]
        AutoSize = False
        Caption = '--'
        Font.Charset = GB2312_CHARSET
        Font.Color = 8421504
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object Bar1: TProgressBar
        Left = 16
        Top = 100
        Width = 396
        Height = 16
        Anchors = [akLeft, akTop, akRight]
        Max = 1000
        Position = 0
        Smooth = True
        Step = 10
        TabOrder = 0
      end
      object LblStep2: TLabel
        Left = 16
        Top = 134
        Width = 250
        Height = 20
        Caption = '--'
        Font.Charset = GB2312_CHARSET
        Font.Color = 3355443
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object LblStepVal2: TLabel
        Left = 250
        Top = 134
        Width = 162
        Height = 20
        Anchors = [akTop, akRight]
        AutoSize = False
        Caption = '--'
        Font.Charset = GB2312_CHARSET
        Font.Color = 8421504
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object Bar2: TProgressBar
        Left = 16
        Top = 158
        Width = 396
        Height = 16
        Anchors = [akLeft, akTop, akRight]
        Max = 1000
        Position = 0
        Smooth = True
        Step = 10
        TabOrder = 1
      end
      object LblStep3: TLabel
        Left = 16
        Top = 192
        Width = 250
        Height = 20
        Caption = '--'
        Font.Charset = GB2312_CHARSET
        Font.Color = 3355443
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object LblStepVal3: TLabel
        Left = 250
        Top = 192
        Width = 162
        Height = 20
        Anchors = [akTop, akRight]
        AutoSize = False
        Caption = '--'
        Font.Charset = GB2312_CHARSET
        Font.Color = 8421504
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object Bar3: TProgressBar
        Left = 16
        Top = 216
        Width = 396
        Height = 16
        Anchors = [akLeft, akTop, akRight]
        Max = 1000
        Position = 0
        Smooth = True
        Step = 10
        TabOrder = 2
      end
      object LblStep4: TLabel
        Left = 16
        Top = 250
        Width = 250
        Height = 20
        Caption = '--'
        Font.Charset = GB2312_CHARSET
        Font.Color = 3355443
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object LblStepVal4: TLabel
        Left = 250
        Top = 250
        Width = 162
        Height = 20
        Anchors = [akTop, akRight]
        AutoSize = False
        Caption = '--'
        Font.Charset = GB2312_CHARSET
        Font.Color = 8421504
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object Bar4: TProgressBar
        Left = 16
        Top = 274
        Width = 396
        Height = 16
        Anchors = [akLeft, akTop, akRight]
        Max = 1000
        Position = 0
        Smooth = True
        Step = 10
        TabOrder = 3
      end
      object LblStep5: TLabel
        Left = 16
        Top = 308
        Width = 250
        Height = 20
        Caption = '--'
        Font.Charset = GB2312_CHARSET
        Font.Color = 3355443
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object LblStepVal5: TLabel
        Left = 250
        Top = 308
        Width = 162
        Height = 20
        Anchors = [akTop, akRight]
        AutoSize = False
        Caption = '--'
        Font.Charset = GB2312_CHARSET
        Font.Color = 8421504
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object Bar5: TProgressBar
        Left = 16
        Top = 332
        Width = 396
        Height = 16
        Anchors = [akLeft, akTop, akRight]
        Max = 1000
        Position = 0
        Smooth = True
        Step = 10
        TabOrder = 4
      end
      object LblFunnelFoot: TLabel
        Left = 16
        Top = 370
        Width = 396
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
      object LblFunnelNote: TLabel
        Left = 16
        Top = 400
        Width = 396
        Height = 180
        Anchors = [akLeft, akTop, akRight]
        AutoSize = False
        Caption = '--'
        Font.Charset = GB2312_CHARSET
        Font.Color = 8421504
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
        WordWrap = True
      end
    end
    object PanelRight: TPanel
      Left = 940
      Top = 0
      Width = 400
      Height = 662
      Align = alRight
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      ParentColor = False
      TabOrder = 1
      object LblSegTitle: TLabel
        Left = 14
        Top = 10
        Width = 260
        Height = 24
        Caption = 'RFM '#20998#32676' / 200 '#20301#23458#25143
        Font.Charset = GB2312_CHARSET
        Font.Color = 2105376
        Font.Height = -19
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object GridSeg: TStringGrid
        Left = 14
        Top = 40
        Width = 372
        Height = 192
        Anchors = [akLeft, akTop, akRight]
        ColCount = 3
        DefaultRowHeight = 20
        FixedCols = 0
        RowCount = 9
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goRangeSelect, goColSizing]
        TabOrder = 0
      end
      object LblSegFoot: TLabel
        Left = 14
        Top = 236
        Width = 372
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
      object MemoInfo: TMemo
        Left = 14
        Top = 262
        Width = 372
        Height = 386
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
        TabOrder = 1
      end
    end
    object PanelCharts: TPanel
      Left = 430
      Top = 0
      Width = 510
      Height = 662
      Align = alClient
      BevelOuter = bvNone
      Color = 15922165
      ParentBackground = False
      ParentColor = False
      TabOrder = 2
      object PanelGMV: TPanel
        Left = 0
        Top = 0
        Width = 510
        Height = 240
        Align = alTop
        BevelOuter = bvNone
        Color = 2562837
        ParentBackground = False
        ParentColor = False
        TabOrder = 0
        object LblGMVTitle: TLabel
          Left = 12
          Top = 8
          Width = 260
          Height = 22
          Caption = 'GMV '#25286#35299' / '#20250#35805' '#215' '#36716#21270' '#215' '#23458#21333#20215
          Font.Charset = GB2312_CHARSET
          Font.Color = 15724527
          Font.Height = -17
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblGMVStat: TLabel
          Left = 12
          Top = 30
          Width = 486
          Height = 44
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
        object PaintGMV: TPaintBox
          Left = 6
          Top = 78
          Width = 496
          Height = 176
          Anchors = [akLeft, akTop, akRight, akBottom]
          OnPaint = PaintGMVPaint
        end
      end
      object PanelAB: TPanel
        Left = 0
        Top = 240
        Width = 510
        Height = 422
        Align = alClient
        BevelOuter = bvNone
        Color = 2562837
        ParentBackground = False
        ParentColor = False
        TabOrder = 1
        object LblABTitle: TLabel
          Left = 12
          Top = 8
          Width = 300
          Height = 22
          Caption = #32467#31639#39029' A/B '#27979#35797' / '#27599#32452' 12,000'
          Font.Charset = GB2312_CHARSET
          Font.Color = 15724527
          Font.Height = -17
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblABStat: TLabel
          Left = 12
          Top = 34
          Width = 486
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
        object PaintAB: TPaintBox
          Left = 6
          Top = 58
          Width = 496
          Height = 290
          Anchors = [akLeft, akTop, akRight, akBottom]
          OnPaint = PaintABPaint
        end
      end
    end
  end
  object PanelBottom: TPanel
    Left = 0
    Top = 842
    Width = 1340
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
    object BtnExportSeg: TButton
      Left = 158
      Top = 13
      Width = 140
      Height = 32
      Caption = #23548#20986#20998#32676' CSV'
      TabOrder = 1
      OnClick = BtnExportSegClick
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
      Width = 906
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
