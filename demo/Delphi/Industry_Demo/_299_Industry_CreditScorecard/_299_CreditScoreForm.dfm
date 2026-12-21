object CreditScoreForm: TCreditScoreForm
  Left = 120
  Top = 60
  Caption = '299 '#34892#19994#20449#29992#35780#20998#21345' '#8212' '#20998#31665' / WOE / PDO'
  ClientHeight = 880
  ClientWidth = 1280
  Color = 15922165
  Constraints.MinHeight = 740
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
    Width = 1280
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
      Width = 360
      Height = 32
      Caption = #20449#29992#35780#20998#21345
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
      Width = 860
      Height = 21
      Caption = '299 '#183' '#36151#27454#23457#25209' '#183' '#20998#31665' '#8594' WOE '#8594' '#36923#36753#22238#24402' '#8594' PDO '#21051#24230' '#183' AUC '#21482#26159#20837#22330#21048#65292'PSI '#25165#35828#26126#36825#25209#20154#36824#22312#19981#22312
      Font.Charset = GB2312_CHARSET
      Font.Color = 7368816
      Font.Height = -16
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object BtnClose: TButton
      Left = 1176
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
    Width = 1280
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
      Width = 1272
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
        Width = 318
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
          Width = 100
          Height = 20
          Caption = #25490#24207#33021#21147' AUC'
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
          Width = 290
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
        Left = 318
        Top = 0
        Width = 318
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
          Width = 90
          Height = 20
          Caption = 'KS '#26368#22823#38388#36317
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
          Width = 290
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
        Left = 636
        Top = 0
        Width = 318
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
          Width = 90
          Height = 20
          Caption = #35777#25454#24378#24230' IV'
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
          Width = 290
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
        Left = 954
        Top = 0
        Width = 318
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
          Width = 90
          Height = 20
          Caption = #31283#23450#24615' PSI'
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
          Width = 290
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
    Width = 1280
    Height = 642
    Align = alClient
    BevelOuter = bvNone
    Color = 15922165
    ParentBackground = False
    ParentColor = False
    TabOrder = 2
    object PanelInfo: TPanel
      Left = 900
      Top = 0
      Width = 380
      Height = 642
      Align = alRight
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      ParentColor = False
      TabOrder = 0
      object LblInfoTitle: TLabel
        Left = 16
        Top = 14
        Width = 200
        Height = 26
        Caption = #36825#24352#22270#22312#35828#20160#20040
        Font.Charset = GB2312_CHARSET
        Font.Color = 2105376
        Font.Height = -21
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object MemoInfo: TMemo
        Left = 16
        Top = 50
        Width = 348
        Height = 578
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
    object PanelGrid: TPanel
      Left = 0
      Top = 402
      Width = 900
      Height = 240
      Align = alBottom
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      ParentColor = False
      TabOrder = 1
      object LblGridTitle: TLabel
        Left = 14
        Top = 8
        Width = 210
        Height = 24
        Caption = #20998#31665#34920' / '#27599#31665#19968#26465#35777#25454
        Font.Charset = GB2312_CHARSET
        Font.Color = 2105376
        Font.Height = -19
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object LblFeature: TLabel
        Left = 250
        Top = 12
        Width = 40
        Height = 20
        Caption = #29305#24449
        Font.Charset = GB2312_CHARSET
        Font.Color = 7368816
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object LblGridIV: TLabel
        Left = 620
        Top = 12
        Width = 264
        Height = 20
        Anchors = [akTop, akRight]
        AutoSize = False
        Caption = '--'
        Font.Charset = GB2312_CHARSET
        Font.Color = 7368816
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object ComboFeature: TComboBox
        Left = 296
        Top = 8
        Width = 180
        Height = 28
        Style = csDropDownList
        Font.Charset = GB2312_CHARSET
        Font.Color = clWindowText
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ItemIndex = 0
        ParentFont = False
        TabOrder = 0
        Text = #25910#20837#65288#21315#20803#65289
        OnChange = ComboFeatureChange
      end
      object GridBins: TStringGrid
        Left = 14
        Top = 42
        Width = 872
        Height = 186
        Anchors = [akLeft, akTop, akRight, akBottom]
        ColCount = 6
        DefaultRowHeight = 26
        FixedCols = 0
        RowCount = 2
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goRangeSelect, goColSizing]
        TabOrder = 1
      end
    end
    object PanelCharts: TPanel
      Left = 0
      Top = 0
      Width = 900
      Height = 402
      Align = alClient
      BevelOuter = bvNone
      Color = 15922165
      ParentBackground = False
      ParentColor = False
      TabOrder = 2
      object PanelROC: TPanel
        Left = 0
        Top = 0
        Width = 450
        Height = 402
        Align = alLeft
        BevelOuter = bvNone
        Color = 2562837
        ParentBackground = False
        ParentColor = False
        TabOrder = 0
        object LblRocTitle: TLabel
          Left = 12
          Top = 8
          Width = 160
          Height = 22
          Caption = 'ROC / '#25490#24207#33021#21147
          Font.Charset = GB2312_CHARSET
          Font.Color = 15724527
          Font.Height = -17
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblRocStat: TLabel
          Left = 12
          Top = 34
          Width = 420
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
        object PaintROC: TPaintBox
          Left = 8
          Top = 60
          Width = 434
          Height = 334
          Anchors = [akLeft, akTop, akRight, akBottom]
          OnPaint = PaintROCPaint
        end
      end
      object PanelScore: TPanel
        Left = 450
        Top = 0
        Width = 450
        Height = 402
        Align = alClient
        BevelOuter = bvNone
        Color = 2562837
        ParentBackground = False
        ParentColor = False
        TabOrder = 1
        object LblScoreTitle: TLabel
          Left = 12
          Top = 8
          Width = 180
          Height = 22
          Caption = #35780#20998#20998#24067' / '#20999#20998
          Font.Charset = GB2312_CHARSET
          Font.Color = 15724527
          Font.Height = -17
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblScoreStat: TLabel
          Left = 12
          Top = 34
          Width = 420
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
        object PaintScore: TPaintBox
          Left = 8
          Top = 60
          Width = 434
          Height = 334
          Anchors = [akLeft, akTop, akRight, akBottom]
          OnPaint = PaintScorePaint
        end
      end
    end
  end
  object PanelBottom: TPanel
    Left = 0
    Top = 822
    Width = 1280
    Height = 58
    Align = alBottom
    BevelOuter = bvNone
    Color = clWhite
    ParentBackground = False
    ParentColor = False
    TabOrder = 3
    object BtnRefit: TButton
      Left = 16
      Top = 13
      Width = 120
      Height = 32
      Caption = #37325#26032#25311#21512
      TabOrder = 0
      OnClick = BtnRefitClick
    end
    object BtnExportBins: TButton
      Left = 148
      Top = 13
      Width = 150
      Height = 32
      Caption = #23548#20986#20998#31665' CSV'
      TabOrder = 1
      OnClick = BtnExportBinsClick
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
      Width = 850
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
