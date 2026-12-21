object SubscriptionDeskForm: TSubscriptionDeskForm
  Left = 100
  Top = 50
  Caption = '306 Subscription'
  ClientHeight = 900
  ClientWidth = 1360
  Color = 15922165
  Constraints.MinHeight = 760
  Constraints.MinWidth = 1180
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
    Width = 1360
    Height = 72
    Align = alTop
    BevelOuter = bvNone
    Color = clWhite
    ParentBackground = False
    ParentColor = False
    TabOrder = 0
    object LblTitle: TLabel
      Left = 18
      Top = 8
      Width = 200
      Height = 36
      Caption = '--'
      Font.Charset = GB2312_CHARSET
      Font.Color = 2105376
      Font.Height = -27
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object LblSubtitle: TLabel
      Left = 20
      Top = 44
      Width = 1120
      Height = 21
      Caption = '--'
      Font.Charset = GB2312_CHARSET
      Font.Color = 7368816
      Font.Height = -16
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object BtnClose: TButton
      Left = 1250
      Top = 18
      Width = 92
      Height = 34
      Anchors = [akTop, akRight]
      Caption = '--'
      TabOrder = 0
      OnClick = BtnCloseClick
    end
  end
  object PanelKpi: TPanel
    Left = 0
    Top = 72
    Width = 1360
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
      Width = 1352
      Height = 100
      Align = alClient
      BevelOuter = bvNone
      Color = 15922165
      ColumnCollection = <
        item
          Value = 34.000000000000000000
        end
        item
          Value = 22.000000000000000000
        end
        item
          Value = 22.000000000000000000
        end
        item
          Value = 22.000000000000000000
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
        Width = 459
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
          Left = 16
          Top = 8
          Width = 90
          Height = 20
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 7368816
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object Val1: TLabel
          Left = 16
          Top = 26
          Width = 200
          Height = 46
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 2105376
          Font.Height = -40
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object Det1: TLabel
          Left = 16
          Top = 70
          Width = 420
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
        Left = 459
        Top = 0
        Width = 297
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
          Width = 110
          Height = 20
          Caption = '--'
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
          Width = 260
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
        Left = 756
        Top = 0
        Width = 298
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
          Width = 110
          Height = 20
          Caption = '--'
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
          Width = 260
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
        Left = 1054
        Top = 0
        Width = 298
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
          Width = 110
          Height = 20
          Caption = '--'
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
          Width = 260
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
    Top = 842
    Width = 1360
    Height = 58
    Align = alBottom
    BevelOuter = bvNone
    Color = clWhite
    ParentBackground = False
    ParentColor = False
    TabOrder = 2
    object BtnResample: TButton
      Left = 16
      Top = 12
      Width = 130
      Height = 34
      Caption = '--'
      TabOrder = 0
      OnClick = BtnResampleClick
    end
    object LblScopeCap: TLabel
      Left = 162
      Top = 20
      Width = 40
      Height = 20
      Caption = '--'
      Font.Charset = GB2312_CHARSET
      Font.Color = 7368816
      Font.Height = -15
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object ComboScope: TComboBox
      Left = 208
      Top = 16
      Width = 110
      Height = 28
      Style = csDropDownList
      TabOrder = 1
      OnChange = ComboScopeChange
    end
    object BtnExport: TButton
      Left = 336
      Top = 12
      Width = 132
      Height = 34
      Caption = '--'
      TabOrder = 2
      OnClick = BtnExportClick
    end
    object BtnAbout: TButton
      Left = 480
      Top = 12
      Width = 88
      Height = 34
      Caption = '--'
      TabOrder = 3
      OnClick = BtnAboutClick
    end
    object LblStatus: TLabel
      Left = 590
      Top = 20
      Width = 750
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
  object PanelBody: TPanel
    Left = 0
    Top = 180
    Width = 1360
    Height = 662
    Align = alClient
    BevelOuter = bvNone
    Color = 15922165
    ParentBackground = False
    ParentColor = False
    TabOrder = 3
    object PanelLeft: TPanel
      Left = 16
      Top = 8
      Width = 412
      Height = 642
      AlignWithMargins = True
      Margins.Left = 16
      Margins.Top = 8
      Margins.Right = 8
      Margins.Bottom = 12
      Align = alLeft
      BevelOuter = bvNone
      Color = 15922165
      ParentBackground = False
      ParentColor = False
      TabOrder = 0
      object PanelCohort: TPanel
        Left = 0
        Top = 0
        Width = 440
        Height = 310
        Align = alTop
        BevelOuter = bvNone
        Color = 2562837
        ParentBackground = False
        ParentColor = False
        TabOrder = 0
        object LblCohortTitle: TLabel
          Left = 16
          Top = 12
          Width = 200
          Height = 24
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = clWhite
          Font.Height = -19
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object PaintCohort: TPaintBox
          Left = 0
          Top = 42
          Width = 440
          Height = 268
          AlignWithMargins = True
          Margins.Left = 8
          Margins.Top = 42
          Margins.Right = 8
          Margins.Bottom = 8
          Align = alClient
          OnPaint = PaintCohortPaint
        end
      end
      object PanelRatio: TPanel
        Left = 0
        Top = 318
        Width = 440
        Height = 324
        AlignWithMargins = True
        Margins.Left = 0
        Margins.Top = 8
        Margins.Right = 0
        Margins.Bottom = 0
        Align = alClient
        BevelOuter = bvNone
        Color = 2562837
        ParentBackground = False
        ParentColor = False
        TabOrder = 1
        object LblRatioTitle: TLabel
          Left = 16
          Top = 12
          Width = 200
          Height = 24
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = clWhite
          Font.Height = -19
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object PaintRatio: TPaintBox
          Left = 8
          Top = 44
          Width = 424
          Height = 272
          AlignWithMargins = True
          Margins.Left = 8
          Margins.Top = 44
          Margins.Right = 8
          Margins.Bottom = 8
          Align = alClient
          OnPaint = PaintRatioPaint
        end
      end
    end
    object PanelRight: TPanel
      Left = 1032
      Top = 8
      Width = 312
      Height = 642
      AlignWithMargins = True
      Margins.Left = 8
      Margins.Top = 8
      Margins.Right = 16
      Margins.Bottom = 12
      Align = alRight
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      ParentColor = False
      TabOrder = 1
      object LblMemoTitle: TLabel
        Left = 16
        Top = 12
        Width = 180
        Height = 24
        Caption = '--'
        Font.Charset = GB2312_CHARSET
        Font.Color = 2105376
        Font.Height = -19
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object MemoInfo: TMemo
        Left = 10
        Top = 44
        Width = 316
        Height = 588
        AlignWithMargins = True
        Margins.Left = 10
        Margins.Top = 44
        Margins.Right = 10
        Margins.Bottom = 10
        Align = alClient
        BorderStyle = bsNone
        Color = clWhite
        Font.Charset = GB2312_CHARSET
        Font.Color = 3158064
        Font.Height = -19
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
    object PanelCenter: TPanel
      Left = 464
      Top = 8
      Width = 536
      Height = 642
      AlignWithMargins = True
      Margins.Left = 0
      Margins.Top = 8
      Margins.Right = 0
      Margins.Bottom = 12
      Align = alClient
      BevelOuter = bvNone
      Color = 15922165
      ParentBackground = False
      ParentColor = False
      TabOrder = 2
      object PanelBridge: TPanel
        Left = 0
        Top = 0
        Width = 536
        Height = 330
        Align = alClient
        BevelOuter = bvNone
        Color = 2562837
        ParentBackground = False
        ParentColor = False
        TabOrder = 1
        object LblBridgeTitle: TLabel
          Left = 16
          Top = 12
          Width = 240
          Height = 24
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = clWhite
          Font.Height = -19
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object PaintBridge: TPaintBox
          Left = 8
          Top = 44
          Width = 520
          Height = 278
          AlignWithMargins = True
          Margins.Left = 8
          Margins.Top = 44
          Margins.Right = 8
          Margins.Bottom = 8
          Align = alClient
          OnPaint = PaintBridgePaint
        end
      end
      object PanelBook: TPanel
        Left = 0
        Top = 396
        Width = 536
        Height = 246
        AlignWithMargins = True
        Margins.Left = 0
        Margins.Top = 8
        Margins.Right = 0
        Margins.Bottom = 0
        Align = alBottom
        BevelOuter = bvNone
        Color = clWhite
        ParentBackground = False
        ParentColor = False
        TabOrder = 0
        object LblBookTitle: TLabel
          Left = 16
          Top = 12
          Width = 200
          Height = 24
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 2105376
          Font.Height = -19
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblBH1: TLabel
          Left = 8
          Top = 46
          Width = 60
          Height = 20
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 7368816
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblBH2: TLabel
          Left = 100
          Top = 46
          Width = 50
          Height = 20
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 7368816
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblBH3: TLabel
          Left = 180
          Top = 46
          Width = 60
          Height = 20
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 7368816
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblBH4: TLabel
          Left = 260
          Top = 46
          Width = 60
          Height = 20
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 7368816
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblBookNote: TLabel
          Left = 14
          Top = 250
          Width = 508
          Height = 40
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
        object GridBook: TStringGrid
          Left = 8
          Top = 70
          Width = 514
          Height = 174
          AlignWithMargins = True
          Margins.Left = 8
          Margins.Top = 70
          Margins.Right = 14
          Margins.Bottom = 0
          Align = alTop
          ColCount = 4
          DefaultRowHeight = 34
          FixedCols = 0
          RowCount = 5
          FixedRows = 0
          Color = clWhite
          Font.Charset = GB2312_CHARSET
          Font.Color = 2105376
          Font.Height = -16
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          Options = [goVertLine, goHorzLine, goColSizing, goThumbTracking]
          ParentFont = False
          ScrollBars = ssNone
          TabOrder = 0
          OnDrawCell = GridBookDrawCell
        end
      end
    end
  end
  object TimerResize: TTimer
    Enabled = False
    Interval = 80
    OnTimer = TimerResizeTimer
    Left = 40
    Top = 8
  end
end
