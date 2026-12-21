object OeePlantForm: TOeePlantForm
  Left = 120
  Top = 60
  Caption = '303 OEE'
  ClientHeight = 860
  ClientWidth = 1240
  Color = 15922165
  Constraints.MinHeight = 800
  Constraints.MinWidth = 1150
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
      Width = 200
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
      Width = 1000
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
      Left = 1136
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
        end
      >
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
        end
      >
      ParentBackground = False
      ParentColor = False
      RowCollection = <
        item
          Value = 100.000000000000000000
        end
      >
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
          Width = 276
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
          Width = 276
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
          Width = 276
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
          Width = 276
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
    Width = 1240
    Height = 622
    Align = alClient
    BevelOuter = bvNone
    Color = 15922165
    ParentBackground = False
    ParentColor = False
    TabOrder = 2
    object PanelCharts: TPanel
      Left = 0
      Top = 0
      Width = 1240
      Height = 372
      Align = alTop
      BevelOuter = bvNone
      Color = 15922165
      ParentBackground = False
      ParentColor = False
      TabOrder = 0
      object PanelLoss: TPanel
        Left = 0
        Top = 0
        Width = 402
        Height = 372
        Align = alLeft
        BevelOuter = bvNone
        Color = 2562837
        ParentBackground = False
        ParentColor = False
        TabOrder = 0
        object LblLossTag: TLabel
          Left = 14
          Top = 8
          Width = 200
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
        object PaintLoss: TPaintBox
          Left = 4
          Top = 34
          Width = 380
          Height = 334
          AlignWithMargins = True
          Margins.Left = 6
          Margins.Top = 0
          Margins.Right = 6
          Margins.Bottom = 6
          Align = alClient
          OnPaint = PaintLossPaint
        end
      end
      object PanelLot: TPanel
        Left = 0
        Top = 0
        Width = 392
        Height = 372
        Align = alRight
        BevelOuter = bvNone
        Color = 2562837
        ParentBackground = False
        ParentColor = False
        TabOrder = 0
        object LblLotTag: TLabel
          Left = 14
          Top = 8
          Width = 200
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
        object PaintLot: TPaintBox
          Left = 4
          Top = 34
          Width = 380
          Height = 334
          AlignWithMargins = True
          Margins.Left = 6
          Margins.Top = 0
          Margins.Right = 6
          Margins.Bottom = 6
          Align = alClient
          OnPaint = PaintLotPaint
        end
      end
      object PanelBalance: TPanel
        Left = 0
        Top = 0
        Width = 1240
        Height = 372
        Align = alClient
        BevelOuter = bvNone
        Color = 2562837
        ParentBackground = False
        ParentColor = False
        TabOrder = 0
        object LblBalanceTag: TLabel
          Left = 14
          Top = 8
          Width = 200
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
        object PaintBalance: TPaintBox
          Left = 4
          Top = 34
          Width = 380
          Height = 334
          AlignWithMargins = True
          Margins.Left = 6
          Margins.Top = 0
          Margins.Right = 6
          Margins.Bottom = 6
          Align = alClient
          OnPaint = PaintBalancePaint
        end
      end
    end
    object PanelLower: TPanel
      Left = 0
      Top = 372
      Width = 1240
      Height = 250
      Align = alClient
      BevelOuter = bvNone
      Color = 15922165
      ParentBackground = False
      ParentColor = False
      TabOrder = 1
      object PanelTable: TPanel
        Left = 0
        Top = 0
        Width = 610
        Height = 250
        Align = alLeft
        BevelOuter = bvNone
        Color = clWhite
        ParentBackground = False
        ParentColor = False
        TabOrder = 0
        object LblTableTitle: TLabel
          Left = 16
          Top = 8
          Width = 400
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
        object PanelHead: TPanel
          Left = 16
          Top = 34
          Width = 578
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
          object LblH1: TLabel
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
          object LblH2: TLabel
            Left = 120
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
          object LblH3: TLabel
            Left = 220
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
          object LblH4: TLabel
            Left = 330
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
        object GridLoss: TStringGrid
          Left = 16
          Top = 64
          Width = 578
          Height = 172
          AlignWithMargins = True
          Margins.Left = 16
          Margins.Top = 0
          Margins.Right = 16
          Margins.Bottom = 10
          Align = alClient
          ColCount = 4
          DefaultRowHeight = 30
          FixedCols = 0
          RowCount = 4
          FixedRows = 0
          Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goColSizing]
          TabOrder = 0
        end
      end
      object PanelMemo: TPanel
        Left = 610
        Top = 0
        Width = 630
        Height = 250
        Align = alClient
        BevelOuter = bvNone
        Color = clWhite
        ParentBackground = False
        ParentColor = False
        TabOrder = 1
        object LblMemoTitle: TLabel
          Left = 16
          Top = 8
          Width = 200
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
        object MemoInfo: TMemo
          Left = 16
          Top = 36
          Width = 598
          Height = 200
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
          TabOrder = 0
        end
      end
    end
  end
  object PanelBottom: TPanel
    Left = 0
    Top = 802
    Width = 1240
    Height = 58
    Align = alBottom
    BevelOuter = bvNone
    Color = clWhite
    ParentBackground = False
    ParentColor = False
    TabOrder = 3
    object BtnShift: TButton
      Left = 16
      Top = 13
      Width = 120
      Height = 32
      Caption = '--'
      TabOrder = 0
      OnClick = BtnShiftClick
    end
    object LblSetupCap: TLabel
      Left = 152
      Top = 20
      Width = 62
      Height = 21
      Caption = '--'
      Font.Charset = GB2312_CHARSET
      Font.Color = 7368816
      Font.Height = -16
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object ComboSetup: TComboBox
      Left = 218
      Top = 15
      Width = 110
      Height = 29
      Style = csDropDownList
      TabOrder = 1
      OnChange = ComboSetupChange
    end
    object BtnExport: TButton
      Left = 344
      Top = 13
      Width = 128
      Height = 32
      Caption = '--'
      TabOrder = 2
      OnClick = BtnExportClick
    end
    object BtnAbout: TButton
      Left = 484
      Top = 13
      Width = 88
      Height = 32
      Caption = '--'
      TabOrder = 3
      OnClick = BtnAboutClick
    end
    object LblStatus: TLabel
      Left = 588
      Top = 20
      Width = 636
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
