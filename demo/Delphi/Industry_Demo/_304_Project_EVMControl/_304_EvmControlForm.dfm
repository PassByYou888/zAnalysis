object EvmControlForm: TEvmControlForm
  Left = 120
  Top = 60
  Caption = '304 EVM'
  ClientHeight = 880
  ClientWidth = 1320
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
      Width = 260
      Height = 32
      Caption = '--'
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
      Width = 1100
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
      Left = 1216
      Top = 20
      Width = 88
      Height = 32
      Anchors = [akTop, akRight]
      Caption = '--'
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
          Caption = '--'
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
          Width = 70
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
    object PanelLeft: TPanel
      Left = 0
      Top = 0
      Width = 348
      Height = 642
      Align = alLeft
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      ParentColor = False
      TabOrder = 0
      object LblForecastTitle: TLabel
        Left = 16
        Top = 8
        Width = 318
        Height = 24
        AlignWithMargins = True
        Margins.Left = 16
        Margins.Top = 8
        Margins.Right = 14
        Margins.Bottom = 6
        Align = alTop
        Caption = '--'
        Font.Charset = GB2312_CHARSET
        Font.Color = 2105376
        Font.Height = -17
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object PanelR1: TPanel
        Left = 0
        Top = 38
        Width = 348
        Height = 64
        Align = alTop
        BevelOuter = bvNone
        TabOrder = 1
        object LblRC1: TLabel
          Left = 16
          Top = 22
          Width = 96
          Height = 21
          Alignment = taLeftJustify
          AutoSize = False
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 3355443
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object LblRV1: TLabel
          Left = 250
          Top = 22
          Width = 82
          Height = 21
          Alignment = taRightJustify
          Anchors = [akTop, akRight]
          AutoSize = False
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 2105376
          Font.Height = -16
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object Bar1: TProgressBar
          Left = 116
          Top = 24
          Width = 124
          Height = 18
          Anchors = [akLeft, akTop, akRight]
          TabOrder = 0
        end
      end
      object PanelR2: TPanel
        Left = 0
        Top = 102
        Width = 348
        Height = 64
        Align = alTop
        BevelOuter = bvNone
        TabOrder = 1
        object LblRC2: TLabel
          Left = 16
          Top = 22
          Width = 96
          Height = 21
          Alignment = taLeftJustify
          AutoSize = False
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 3355443
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object LblRV2: TLabel
          Left = 250
          Top = 22
          Width = 82
          Height = 21
          Alignment = taRightJustify
          Anchors = [akTop, akRight]
          AutoSize = False
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 2105376
          Font.Height = -16
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object Bar2: TProgressBar
          Left = 116
          Top = 24
          Width = 124
          Height = 18
          Anchors = [akLeft, akTop, akRight]
          TabOrder = 0
        end
      end
      object PanelR3: TPanel
        Left = 0
        Top = 166
        Width = 348
        Height = 64
        Align = alTop
        BevelOuter = bvNone
        TabOrder = 1
        object LblRC3: TLabel
          Left = 16
          Top = 22
          Width = 96
          Height = 21
          Alignment = taLeftJustify
          AutoSize = False
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 3355443
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object LblRV3: TLabel
          Left = 250
          Top = 22
          Width = 82
          Height = 21
          Alignment = taRightJustify
          Anchors = [akTop, akRight]
          AutoSize = False
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 2105376
          Font.Height = -16
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object Bar3: TProgressBar
          Left = 116
          Top = 24
          Width = 124
          Height = 18
          Anchors = [akLeft, akTop, akRight]
          TabOrder = 0
        end
      end
      object PanelR4: TPanel
        Left = 0
        Top = 230
        Width = 348
        Height = 64
        Align = alTop
        BevelOuter = bvNone
        TabOrder = 1
        object LblRC4: TLabel
          Left = 16
          Top = 22
          Width = 96
          Height = 21
          Alignment = taLeftJustify
          AutoSize = False
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 3355443
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object LblRV4: TLabel
          Left = 250
          Top = 22
          Width = 82
          Height = 21
          Alignment = taRightJustify
          Anchors = [akTop, akRight]
          AutoSize = False
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 2105376
          Font.Height = -16
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object Bar4: TProgressBar
          Left = 116
          Top = 24
          Width = 124
          Height = 18
          Anchors = [akLeft, akTop, akRight]
          TabOrder = 0
        end
      end
      object PanelR5: TPanel
        Left = 0
        Top = 294
        Width = 348
        Height = 64
        Align = alTop
        BevelOuter = bvNone
        TabOrder = 1
        object LblRC5: TLabel
          Left = 16
          Top = 22
          Width = 96
          Height = 21
          Alignment = taLeftJustify
          AutoSize = False
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 3355443
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object LblRV5: TLabel
          Left = 250
          Top = 22
          Width = 82
          Height = 21
          Alignment = taRightJustify
          Anchors = [akTop, akRight]
          AutoSize = False
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 2105376
          Font.Height = -16
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object Bar5: TProgressBar
          Left = 116
          Top = 24
          Width = 124
          Height = 18
          Anchors = [akLeft, akTop, akRight]
          TabOrder = 0
        end
      end
      object LblFScale: TLabel
        Left = 16
        Top = 358
        Width = 318
        Height = 24
        AlignWithMargins = True
        Margins.Left = 16
        Margins.Top = 0
        Margins.Right = 14
        Margins.Bottom = 2
        Align = alTop
        AutoSize = False
        Caption = '--'
        Font.Charset = GB2312_CHARSET
        Font.Color = 8421504
        Font.Height = -14
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object LblFNote: TLabel
        Left = 16
        Top = 384
        Width = 318
        Height = 78
        AlignWithMargins = True
        Margins.Left = 16
        Margins.Top = 0
        Margins.Right = 14
        Margins.Bottom = 0
        Align = alTop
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
      object MemoHow: TMemo
        Left = 16
        Top = 468
        Width = 318
        Height = 162
        AlignWithMargins = True
        Margins.Left = 16
        Margins.Top = 6
        Margins.Right = 14
        Margins.Bottom = 12
        Align = alClient
        BorderStyle = bsNone
        Color = clWhite
        Font.Charset = GB2312_CHARSET
        Font.Color = 3355443
        Font.Height = -14
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        Lines.Strings = (
          '--')
        ParentFont = False
        ReadOnly = True
        ScrollBars = ssVertical
        TabOrder = 6
      end
    end
    object PanelRight: TPanel
      Left = 940
      Top = 0
      Width = 380
      Height = 642
      Align = alRight
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      ParentColor = False
      TabOrder = 1
      object LblNetTitle: TLabel
        Left = 16
        Top = 8
        Width = 340
        Height = 24
        AlignWithMargins = True
        Margins.Left = 16
        Margins.Top = 8
        Margins.Right = 10
        Margins.Bottom = 4
        Align = alTop
        Caption = '--'
        Font.Charset = GB2312_CHARSET
        Font.Color = 2105376
        Font.Height = -17
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object PanelNetHead: TPanel
        Left = 16
        Top = 36
        Width = 348
        Height = 30
        AlignWithMargins = True
        Margins.Left = 16
        Margins.Top = 0
        Margins.Right = 16
        Margins.Bottom = 0
        Align = alTop
        BevelOuter = bvNone
        Color = 15790320
        ParentBackground = False
        ParentColor = False
        TabOrder = 1
        object LblNH1: TLabel
          Left = 8
          Top = 5
          Width = 60
          Height = 20
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 3355443
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblNH2: TLabel
          Left = 130
          Top = 5
          Width = 60
          Height = 20
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 3355443
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblNH3: TLabel
          Left = 200
          Top = 5
          Width = 60
          Height = 20
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 3355443
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblNH4: TLabel
          Left = 270
          Top = 5
          Width = 60
          Height = 20
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 3355443
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
      end
      object GridNet: TStringGrid
        Left = 16
        Top = 66
        Width = 348
        Height = 186
        AlignWithMargins = True
        Margins.Left = 16
        Margins.Top = 0
        Margins.Right = 16
        Margins.Bottom = 8
        Align = alTop
        ColCount = 4
        DefaultRowHeight = 30
        FixedCols = 0
        RowCount = 5
        FixedRows = 0
        ScrollBars = ssNone
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goColSizing]
        TabOrder = 2
      end
      object LblMemoTitle: TLabel
        Left = 16
        Top = 260
        Width = 340
        Height = 24
        AlignWithMargins = True
        Margins.Left = 16
        Margins.Top = 0
        Margins.Right = 10
        Margins.Bottom = 4
        Align = alTop
        Caption = '--'
        Font.Charset = GB2312_CHARSET
        Font.Color = 2105376
        Font.Height = -17
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object MemoInfo: TMemo
        Left = 16
        Top = 288
        Width = 348
        Height = 344
        AlignWithMargins = True
        Margins.Left = 16
        Margins.Top = 0
        Margins.Right = 16
        Margins.Bottom = 10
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
        TabOrder = 3
      end
    end
    object PanelCenter: TPanel
      Left = 348
      Top = 0
      Width = 592
      Height = 642
      Align = alClient
      BevelOuter = bvNone
      Color = 15922165
      ParentBackground = False
      ParentColor = False
      TabOrder = 2
      object PanelCurves: TPanel
        Left = 0
        Top = 0
        Width = 592
        Height = 340
        Align = alTop
        BevelOuter = bvNone
        Color = 2562837
        ParentBackground = False
        ParentColor = False
        TabOrder = 0
        object LblCurveTag: TLabel
          Left = 14
          Top = 8
          Width = 320
          Height = 26
          AlignWithMargins = True
          Margins.Left = 14
          Margins.Top = 8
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
        object PaintCurves: TPaintBox
          Left = 0
          Top = 34
          Width = 592
          Height = 306
          AlignWithMargins = True
          Margins.Left = 6
          Margins.Top = 0
          Margins.Right = 6
          Margins.Bottom = 6
          Align = alClient
          OnPaint = PaintCurvesPaint
        end
      end
      object PanelGantt: TPanel
        Left = 0
        Top = 340
        Width = 592
        Height = 302
        Align = alClient
        BevelOuter = bvNone
        Color = 2562837
        ParentBackground = False
        ParentColor = False
        TabOrder = 1
        object LblGanttTag: TLabel
          Left = 14
          Top = 8
          Width = 320
          Height = 26
          AlignWithMargins = True
          Margins.Left = 14
          Margins.Top = 8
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
        object PaintGantt: TPaintBox
          Left = 0
          Top = 34
          Width = 592
          Height = 268
          AlignWithMargins = True
          Margins.Left = 6
          Margins.Top = 0
          Margins.Right = 6
          Margins.Bottom = 6
          Align = alClient
          OnPaint = PaintGanttPaint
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
    object BtnResample: TButton
      Left = 16
      Top = 13
      Width = 128
      Height = 32
      Caption = '--'
      TabOrder = 0
      OnClick = BtnResampleClick
    end
    object LblDateCap: TLabel
      Left = 160
      Top = 20
      Width = 60
      Height = 21
      Caption = '--'
      Font.Charset = GB2312_CHARSET
      Font.Color = 7368816
      Font.Height = -16
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object ComboDate: TComboBox
      Left = 224
      Top = 15
      Width = 116
      Height = 29
      Style = csDropDownList
      TabOrder = 1
      OnChange = ComboDateChange
    end
    object LblMethodCap: TLabel
      Left = 356
      Top = 20
      Width = 60
      Height = 21
      Caption = '--'
      Font.Charset = GB2312_CHARSET
      Font.Color = 7368816
      Font.Height = -16
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object ComboMethod: TComboBox
      Left = 420
      Top = 15
      Width = 132
      Height = 29
      Style = csDropDownList
      TabOrder = 2
      OnChange = ComboMethodChange
    end
    object BtnExport: TButton
      Left = 572
      Top = 13
      Width = 136
      Height = 32
      Caption = '--'
      TabOrder = 3
      OnClick = BtnExportClick
    end
    object BtnAbout: TButton
      Left = 720
      Top = 13
      Width = 88
      Height = 32
      Caption = '--'
      TabOrder = 4
      OnClick = BtnAboutClick
    end
    object LblStatus: TLabel
      Left = 824
      Top = 20
      Width = 480
      Height = 21
      Anchors = [akLeft, akTop, akRight]
      AutoSize = False
      Caption = '--'
      EllipsisPosition = epEndEllipsis
      Font.Charset = GB2312_CHARSET
      Font.Color = 8421504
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
    Left = 32
    Top = 32
  end
end
