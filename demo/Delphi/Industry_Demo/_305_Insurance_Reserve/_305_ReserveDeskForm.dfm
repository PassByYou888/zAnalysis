object ReserveDeskForm: TReserveDeskForm
  Left = 120
  Top = 60
  Caption = '305 Reserve'
  ClientHeight = 880
  ClientWidth = 1320
  Color = 15922165
  Constraints.MinHeight = 780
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
      Width = 220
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
      Width = 470
      Height = 642
      Align = alLeft
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      ParentColor = False
      TabOrder = 0
      object LblTriTitle: TLabel
        Left = 16
        Top = 8
        Width = 400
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
      object PanelTriHead: TPanel
        Left = 16
        Top = 38
        Width = 438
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
        object LblTH0: TLabel
          Left = 8
          Top = 5
          Width = 40
          Height = 20
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 3355443
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblTH1: TLabel
          Left = 100
          Top = 5
          Width = 50
          Height = 20
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 3355443
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblTH2: TLabel
          Left = 170
          Top = 5
          Width = 50
          Height = 20
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 3355443
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblTH3: TLabel
          Left = 240
          Top = 5
          Width = 50
          Height = 20
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 3355443
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblTH4: TLabel
          Left = 310
          Top = 5
          Width = 50
          Height = 20
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 3355443
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblTH5: TLabel
          Left = 380
          Top = 5
          Width = 50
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
      object LblTriNote: TLabel
        Left = 16
        Top = 548
        Width = 438
        Height = 78
        AlignWithMargins = True
        Margins.Left = 16
        Margins.Top = 8
        Margins.Right = 16
        Margins.Bottom = 16
        Align = alBottom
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
      object GridTri: TStringGrid
        Left = 16
        Top = 68
        Width = 438
        Height = 480
        AlignWithMargins = True
        Margins.Left = 16
        Margins.Top = 0
        Margins.Right = 16
        Margins.Bottom = 0
        Align = alClient
        ColCount = 6
        DefaultDrawing = False
        DefaultRowHeight = 60
        FixedCols = 0
        RowCount = 5
        FixedRows = 0
        ScrollBars = ssNone
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goColSizing]
        TabOrder = 2
        OnDrawCell = GridTriDrawCell
      end
    end
    object PanelRight: TPanel
      Left = 920
      Top = 0
      Width = 400
      Height = 642
      Align = alRight
      BevelOuter = bvNone
      Color = clWhite
      ParentBackground = False
      ParentColor = False
      TabOrder = 1
      object LblTableTitle: TLabel
        Left = 16
        Top = 8
        Width = 340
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
      object PanelDetHead: TPanel
        Left = 16
        Top = 38
        Width = 368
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
        object LblDH1: TLabel
          Left = 8
          Top = 5
          Width = 45
          Height = 20
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 3355443
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblDH2: TLabel
          Left = 90
          Top = 5
          Width = 45
          Height = 20
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 3355443
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblDH3: TLabel
          Left = 160
          Top = 5
          Width = 45
          Height = 20
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 3355443
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblDH4: TLabel
          Left = 230
          Top = 5
          Width = 45
          Height = 20
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 3355443
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object LblDH5: TLabel
          Left = 300
          Top = 5
          Width = 58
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
      object GridDetail: TStringGrid
        Left = 16
        Top = 68
        Width = 368
        Height = 200
        AlignWithMargins = True
        Margins.Left = 16
        Margins.Top = 0
        Margins.Right = 30
        Margins.Bottom = 8
        Align = alTop
        ColCount = 5
        DefaultRowHeight = 40
        FixedCols = 0
        RowCount = 5
        FixedRows = 0
        ScrollBars = ssNone
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goColSizing]
        TabOrder = 2
      end
      object LblMemoTitle: TLabel
        Left = 16
        Top = 276
        Width = 340
        Height = 24
        AlignWithMargins = True
        Margins.Left = 16
        Margins.Top = 0
        Margins.Right = 14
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
        Top = 304
        Width = 368
        Height = 326
        AlignWithMargins = True
        Margins.Left = 16
        Margins.Top = 0
        Margins.Right = 16
        Margins.Bottom = 12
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
      Left = 470
      Top = 0
      Width = 450
      Height = 642
      Align = alClient
      BevelOuter = bvNone
      Color = 15922165
      ParentBackground = False
      ParentColor = False
      TabOrder = 2
      object PanelUltimate: TPanel
        Left = 0
        Top = 0
        Width = 450
        Height = 340
        Align = alTop
        BevelOuter = bvNone
        Color = 2562837
        ParentBackground = False
        ParentColor = False
        TabOrder = 0
        object LblUltTitle: TLabel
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
        object PaintUltimate: TPaintBox
          Left = 0
          Top = 34
          Width = 450
          Height = 306
          AlignWithMargins = True
          Margins.Left = 6
          Margins.Top = 0
          Margins.Right = 6
          Margins.Bottom = 6
          Align = alClient
          OnPaint = PaintUltimatePaint
        end
      end
      object PanelRatio: TPanel
        Left = 0
        Top = 340
        Width = 450
        Height = 302
        Align = alClient
        BevelOuter = bvNone
        Color = 2562837
        ParentBackground = False
        ParentColor = False
        TabOrder = 1
        object LblRatioTitle: TLabel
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
        object PaintRatio: TPaintBox
          Left = 0
          Top = 34
          Width = 450
          Height = 268
          AlignWithMargins = True
          Margins.Left = 6
          Margins.Top = 0
          Margins.Right = 6
          Margins.Bottom = 6
          Align = alClient
          OnPaint = PaintRatioPaint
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
      Width = 120
      Height = 32
      Caption = '--'
      TabOrder = 0
      OnClick = BtnResampleClick
    end
    object LblSensCap: TLabel
      Left = 152
      Top = 20
      Width = 56
      Height = 21
      Caption = '--'
      Font.Charset = GB2312_CHARSET
      Font.Color = 7368816
      Font.Height = -16
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object ComboSens: TComboBox
      Left = 212
      Top = 15
      Width = 128
      Height = 29
      Style = csDropDownList
      TabOrder = 1
      OnChange = ComboSensChange
    end
    object BtnExport: TButton
      Left = 356
      Top = 13
      Width = 144
      Height = 32
      Caption = '--'
      TabOrder = 2
      OnClick = BtnExportClick
    end
    object BtnAbout: TButton
      Left = 512
      Top = 13
      Width = 88
      Height = 32
      Caption = '--'
      TabOrder = 3
      OnClick = BtnAboutClick
    end
    object LblStatus: TLabel
      Left = 616
      Top = 20
      Width = 688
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
