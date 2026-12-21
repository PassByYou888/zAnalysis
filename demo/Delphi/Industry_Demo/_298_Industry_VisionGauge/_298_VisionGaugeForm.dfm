object VisionGaugeForm: TVisionGaugeForm
  Left = 140
  Top = 70
  Caption = '298 '#26426#22120#35270#35273#27979#37327#21488' '#8212' '#20122#20687#32032#27979#23485' / '#28938#30424#20998#21106
  ClientHeight = 840
  ClientWidth = 1240
  Color = 15922165
  Constraints.MinHeight = 700
  Constraints.MinWidth = 1080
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
    Width = 1240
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
      Width = 640
      Height = 32
      Caption = #26426#22120#35270#35273#27979#37327#21488' '#8212' '#20122#20687#32032#27979#23485' / '#28938#30424#20998#21106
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
      Width = 760
      Height = 21
      Caption = '298 '#183' '#21046#36896#19994' '#183' '#21516#19968#24103#19978#26082#37327#23610#23544#21448#25968#28938#30424#65292#28784#23576#28857#24517#39035#34987#28388#25481
      Font.Charset = GB2312_CHARSET
      Font.Color = 7368816
      Font.Height = -16
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object BtnClose: TButton
      Left = 1136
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
    Width = 1240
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
      Width = 1232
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
        Width = 308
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
          Width = 80
          Height = 20
          Caption = #26412#20307#23485#24230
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
          Width = 120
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
          Width = 280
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
        Left = 308
        Top = 0
        Width = 308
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
          Caption = #36793#32536#24378#24230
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
          Width = 160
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
          Width = 280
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
        Left = 616
        Top = 0
        Width = 308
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
          Width = 80
          Height = 20
          Caption = #28938#30424#25968#37327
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
          Width = 90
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
          Width = 280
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
        Left = 924
        Top = 0
        Width = 308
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
          Width = 100
          Height = 20
          Caption = #26368#23567#22635#20805#29575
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
          Width = 120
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
          Width = 280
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
  object PanelBottom: TPanel
    Left = 0
    Top = 784
    Width = 1240
    Height = 56
    Align = alBottom
    BevelOuter = bvNone
    Color = clWhite
    ParentBackground = False
    ParentColor = False
    TabOrder = 2
    object LblStatus: TLabel
      Left = 436
      Top = 18
      Width = 788
      Height = 21
      Anchors = [akLeft, akTop, akRight]
      AutoSize = False
      Caption = #23601#32490
      EllipsisPosition = epEndEllipsis
      Font.Charset = GB2312_CHARSET
      Font.Color = 7368816
      Font.Height = -15
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object BtnRemeasure: TButton
      Left = 16
      Top = 12
      Width = 132
      Height = 32
      Caption = #37325#26032#27979#37327
      TabOrder = 0
      OnClick = BtnRemeasureClick
    end
    object BtnExportCsv: TButton
      Left = 160
      Top = 12
      Width = 156
      Height = 32
      Caption = #23548#20986#28938#30424' CSV'
      TabOrder = 1
      OnClick = BtnExportCsvClick
    end
    object BtnAbout: TButton
      Left = 328
      Top = 12
      Width = 92
      Height = 32
      Caption = #20851#20110
      TabOrder = 2
      OnClick = BtnAboutClick
    end
  end
  object PanelBody: TPanel
    Left = 0
    Top = 180
    Width = 1240
    Height = 604
    Align = alClient
    BevelOuter = bvNone
    Color = 15922165
    ParentBackground = False
    ParentColor = False
    TabOrder = 3
    object PanelInfo: TPanel
      Left = 860
      Top = 0
      Width = 380
      Height = 604
      Align = alRight
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      ParentColor = False
      TabOrder = 0
      object LblInfoTitle: TLabel
        Left = 16
        Top = 12
        Width = 180
        Height = 24
        Caption = #36825#24352#22270#22312#35828#20160#20040
        Font.Charset = GB2312_CHARSET
        Font.Color = 2105376
        Font.Height = -19
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object MemoInfo: TMemo
        Left = 14
        Top = 44
        Width = 352
        Height = 546
        Anchors = [akLeft, akTop, akRight, akBottom]
        BorderStyle = bsNone
        Color = clWhite
        Font.Charset = GB2312_CHARSET
        Font.Color = 3355443
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        Lines.Strings = (
          '正在加载')
        ParentFont = False
        ReadOnly = True
        ScrollBars = ssVertical
        TabOrder = 0
      end
    end
    object PanelCenter: TPanel
      Left = 0
      Top = 0
      Width = 860
      Height = 604
      Align = alClient
      BevelOuter = bvNone
      Color = 15922165
      ParentBackground = False
      ParentColor = False
      TabOrder = 1
      object PanelStrip: TPanel
        Left = 0
        Top = 368
        Width = 860
        Height = 236
        Align = alBottom
        BevelOuter = bvNone
        Color = 15922165
        ParentBackground = False
        ParentColor = False
        TabOrder = 0
        object PanelProfile: TPanel
          Left = 0
          Top = 0
          Width = 400
          Height = 236
          Align = alLeft
          BevelOuter = bvNone
          Color = 15922165
          ParentBackground = False
          ParentColor = False
          TabOrder = 0
          object PaintProfile: TPaintBox
            Left = 0
            Top = 0
            Width = 388
            Height = 228
            AlignWithMargins = True
            Margins.Left = 0
            Margins.Top = 0
            Margins.Right = 12
            Margins.Bottom = 8
            Align = alClient
            OnPaint = PaintProfilePaint
          end
        end
        object PanelTable: TPanel
          Left = 400
          Top = 0
          Width = 460
          Height = 236
          Align = alClient
          BevelOuter = bvNone
          Color = clWhite
          ParentBackground = False
          ParentColor = False
          TabOrder = 1
          object LblTableTitle: TLabel
            Left = 12
            Top = 8
            Width = 300
            Height = 21
            Caption = #28938#30424#34920' / '#38754#31215' '#8805' 100 '#20687#32032#65292'8 '#36830#36890#65288#21487#36873#20013#22797#21046#65289
            Font.Charset = GB2312_CHARSET
            Font.Color = 2105376
            Font.Height = -15
            Font.Name = 'Microsoft YaHei UI'
            Font.Style = []
            ParentFont = False
          end
          object GridBlobs: TStringGrid
            Left = 12
            Top = 34
            Width = 436
            Height = 192
            Anchors = [akLeft, akTop, akRight, akBottom]
            ColCount = 6
            DefaultRowHeight = 26
            FixedCols = 0
            RowCount = 4
            FixedRows = 1
            Font.Charset = GB2312_CHARSET
            Font.Color = 3355443
            Font.Height = -15
            Font.Name = 'Microsoft YaHei UI'
            Font.Style = []
            Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goRowSelect, goColSizing]
            ParentFont = False
            ScrollBars = ssNone
            TabOrder = 0
          end
        end
      end
      object PanelFrame: TPanel
        Left = 0
        Top = 0
        Width = 860
        Height = 368
        Align = alClient
        BevelOuter = bvNone
        Color = 15922165
        ParentBackground = False
        ParentColor = False
        TabOrder = 1
        object PaintFrame: TPaintBox
          Left = 12
          Top = 8
          Width = 836
          Height = 352
          AlignWithMargins = True
          Margins.Left = 12
          Margins.Top = 8
          Margins.Right = 12
          Margins.Bottom = 8
          Align = alClient
          OnPaint = PaintFramePaint
        end
      end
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
