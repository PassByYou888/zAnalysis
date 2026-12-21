object PerformanceDeskForm: TPerformanceDeskForm
  Left = 103
  Top = 47
  Caption = '302 '#19994#32489#19982#24402#22240#21488' '#8212' '#20928#20540' / '#22238#25764' / Brinson'
  ClientHeight = 880
  ClientWidth = 1320
  Color = 15922165
  Constraints.MinHeight = 760
  Constraints.MinWidth = 1140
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
    Width = 1320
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
      Width = 280
      Height = 32
      Caption = #19994#32489#19982#24402#22240#21488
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
      Width = 1000
      Height = 21
      Caption = '302 '#183' '#37329#34701' '#183' 252 '#20010#20132#26131#26085' / '#19968#20010#22522#20934' / '#19968#27425#19971#22825#26292#36300' '#183' '#22836#26465#25910#30410#22909#30475#65292#36335#24452#25165#20915#23450#23458#25143#29100#19981#29100#24471#20303
      Font.Charset = GB2312_CHARSET
      Font.Color = 7368816
      Font.Height = -16
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object BtnClose: TButton
      Left = 1216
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
    Width = 1320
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
      Width = 1312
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
        Width = 328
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
          Top = 8
          Width = 70
          Height = 20
          Caption = #24180#21270#25910#30410
          Font.Charset = GB2312_CHARSET
          Font.Color = 7368816
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object Val1: TLabel
          Left = 14
          Top = 28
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
          Top = 68
          Width = 296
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
        Left = 328
        Top = 0
        Width = 328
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
          Top = 8
          Width = 60
          Height = 20
          Caption = #22799#26222
          Font.Charset = GB2312_CHARSET
          Font.Color = 7368816
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object Val2: TLabel
          Left = 14
          Top = 28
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
          Top = 68
          Width = 296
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
        Left = 656
        Top = 0
        Width = 328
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
          Top = 8
          Width = 70
          Height = 20
          Caption = #26368#22823#22238#25764
          Font.Charset = GB2312_CHARSET
          Font.Color = 7368816
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object Val3: TLabel
          Left = 14
          Top = 28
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
          Top = 68
          Width = 296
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
        Left = 984
        Top = 0
        Width = 328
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
          Top = 8
          Width = 70
          Height = 20
          Caption = #20449#24687#27604#29575
          Font.Charset = GB2312_CHARSET
          Font.Color = 7368816
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object Val4: TLabel
          Left = 14
          Top = 28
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
          Top = 68
          Width = 296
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
    Width = 1320
    Height = 642
    Align = alClient
    BevelOuter = bvNone
    Color = 15922165
    ParentBackground = False
    ParentColor = False
    TabOrder = 2
    object PanelHero: TPanel
      Left = 0
      Top = 0
      Width = 1320
      Height = 336
      Align = alTop
      BevelOuter = bvNone
      Color = 2562837
      ParentBackground = False
      ParentColor = False
      TabOrder = 0
      object LblHeroTitle: TLabel
        Left = 16
        Top = 8
        Width = 280
        Height = 22
        Caption = #32047#35745#20928#20540' / '#32452#21512#19982#22522#20934
        Font.Charset = GB2312_CHARSET
        Font.Color = 15724527
        Font.Height = -17
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object LblHeroStat: TLabel
        Left = 16
        Top = 32
        Width = 900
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
      object LblLegendP: TLabel
        Left = 16
        Top = 308
        Width = 70
        Height = 20
        Caption = #32452#21512
        Font.Charset = GB2312_CHARSET
        Font.Color = 16750848
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object LblLegendB: TLabel
        Left = 74
        Top = 308
        Width = 70
        Height = 20
        Caption = #22522#20934
        Font.Charset = GB2312_CHARSET
        Font.Color = 12829635
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object LblLegendDD: TLabel
        Left = 132
        Top = 308
        Width = 150
        Height = 20
        Caption = #22238#25764#21306#38388
        Font.Charset = GB2312_CHARSET
        Font.Color = 8421631
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object PaintWealth: TPaintBox
        Left = 8
        Top = 56
        Width = 1304
        Height = 248
        Anchors = [akLeft, akTop, akRight, akBottom]
        OnPaint = PaintWealthPaint
      end
    end
    object PanelLower: TPanel
      Left = 0
      Top = 336
      Width = 1320
      Height = 306
      Align = alClient
      BevelOuter = bvNone
      Color = 15922165
      ParentBackground = False
      ParentColor = False
      TabOrder = 1
      object PanelUnder: TPanel
        Left = 0
        Top = 0
        Width = 470
        Height = 306
        Align = alLeft
        BevelOuter = bvNone
        Color = 2562837
        ParentBackground = False
        ParentColor = False
        TabOrder = 0
        object LblUnderTitle: TLabel
          Left = 14
          Top = 8
          Width = 240
          Height = 22
          AlignWithMargins = True
          Margins.Left = 14
          Margins.Top = 6
          Margins.Right = 10
          Margins.Bottom = 0
          Align = alTop
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 15724527
          Font.Height = -17
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblUnderStat: TLabel
          Left = 14
          Top = 32
          Width = 442
          Height = 22
          AlignWithMargins = True
          Margins.Left = 14
          Margins.Top = 2
          Margins.Right = 10
          Margins.Bottom = 4
          Align = alTop
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 12829635
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object PaintUnder: TPaintBox
          Left = 6
          Top = 56
          Width = 458
          Height = 244
          Align = alClient
          OnPaint = PaintUnderPaint
        end
      end
      object PanelRight: TPanel
        Left = 470
        Top = 0
        Width = 850
        Height = 306
        Align = alClient
        BevelOuter = bvNone
        Color = clWhite
        ParentBackground = False
        ParentColor = False
        TabOrder = 1
        object LblBrTitle: TLabel
          Left = 16
          Top = 8
          Width = 360
          Height = 26
          AlignWithMargins = True
          Margins.Left = 16
          Margins.Top = 8
          Margins.Right = 10
          Margins.Bottom = 2
          Align = alTop
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 2105376
          Font.Height = -19
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblBrFoot: TLabel
          Left = 16
          Top = 276
          Width = 820
          Height = 22
          AlignWithMargins = True
          Margins.Left = 16
          Margins.Top = 0
          Margins.Right = 16
          Margins.Bottom = 6
          Align = alBottom
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 7368816
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object GridBr: TStringGrid
          Left = 16
          Top = 40
          Width = 486
          Height = 150
          Align = alLeft
          AlignWithMargins = True
          Margins.Left = 16
          Margins.Top = 6
          Margins.Right = 6
          Margins.Bottom = 6
          ColCount = 5
          DefaultRowHeight = 24
          FixedCols = 0
          RowCount = 5
          Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goRangeSelect, goColSizing]
          TabOrder = 0
        end
        object MemoInfo: TMemo
          Left = 512
          Top = 40
          Width = 330
          Height = 230
          AlignWithMargins = True
          Margins.Left = 6
          Margins.Top = 6
          Margins.Right = 8
          Margins.Bottom = 8
          Align = alClient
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
    end
  end
  object PanelBottom: TPanel
    Left = 0
    Top = 822
    Width = 1320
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
      Caption = #25442#19968#24180#25968#25454
      TabOrder = 0
      OnClick = BtnReplayClick
    end
    object BtnExportBr: TButton
      Left = 158
      Top = 13
      Width = 150
      Height = 32
      Caption = #23548#20986#24402#22240' CSV'
      TabOrder = 1
      OnClick = BtnExportBrClick
    end
    object BtnAbout: TButton
      Left = 320
      Top = 13
      Width = 88
      Height = 32
      Caption = #20851#20110
      TabOrder = 2
      OnClick = BtnAboutClick
    end
    object LblStatus: TLabel
      Left = 424
      Top = 19
      Width = 886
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
