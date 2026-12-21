object MaintDeskForm: TMaintDeskForm
  Left = 100
  Top = 45
  Caption = '309 Maintenance'
  ClientHeight = 900
  ClientWidth = 1360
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
      Width = 300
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
          Value = 27.000000000000000000
        end
        item
          Value = 23.000000000000000000
        end
        item
          Value = 23.000000000000000000
        end
        item
          Value = 27.000000000000000000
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
        Width = 365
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
          Width = 260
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
          Width = 300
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
        Left = 365
        Top = 0
        Width = 311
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
          Left = 16
          Top = 8
          Width = 100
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
          Left = 16
          Top = 28
          Width = 200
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
          Left = 16
          Top = 68
          Width = 300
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
        Left = 676
        Top = 0
        Width = 311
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
          Left = 16
          Top = 8
          Width = 100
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
          Left = 16
          Top = 28
          Width = 200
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
          Left = 16
          Top = 68
          Width = 300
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
        Left = 987
        Top = 0
        Width = 365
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
          Left = 16
          Top = 8
          Width = 100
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
          Left = 16
          Top = 26
          Width = 260
          Height = 46
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 2105376
          Font.Height = -40
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object Det4: TLabel
          Left = 16
          Top = 70
          Width = 300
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
    object LblProfileCap: TLabel
      Left = 16
      Top = 20
      Width = 60
      Height = 20
      Caption = '--'
      Font.Charset = GB2312_CHARSET
      Font.Color = 7368816
      Font.Height = -15
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object ComboProfile: TComboBox
      Left = 78
      Top = 16
      Width = 168
      Height = 28
      Style = csDropDownList
      TabOrder = 0
      OnChange = ComboProfileChange
    end
    object LblMulCap: TLabel
      Left = 262
      Top = 20
      Width = 76
      Height = 20
      Caption = '--'
      Font.Charset = GB2312_CHARSET
      Font.Color = 7368816
      Font.Height = -15
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object ComboFailure: TComboBox
      Left = 342
      Top = 16
      Width = 100
      Height = 28
      Style = csDropDownList
      TabOrder = 1
      OnChange = ComboFailureChange
    end
    object BtnExport: TButton
      Left = 458
      Top = 12
      Width = 138
      Height = 34
      Caption = '--'
      TabOrder = 2
      OnClick = BtnExportClick
    end
    object BtnAbout: TButton
      Left = 608
      Top = 12
      Width = 88
      Height = 34
      Caption = '--'
      TabOrder = 3
      OnClick = BtnAboutClick
    end
    object LblStatus: TLabel
      Left = 712
      Top = 20
      Width = 632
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
    object PanelSide: TPanel
      Left = 1046
      Top = 8
      Width = 298
      Height = 642
      AlignWithMargins = True
      Margins.Left = 8
      Margins.Top = 8
      Margins.Right = 16
      Margins.Bottom = 12
      Align = alRight
      BevelOuter = bvNone
      Color = 2562837
      ParentBackground = False
      ParentColor = False
      TabOrder = 0
      object LblPolicyTitle: TLabel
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
      object PaintPolicy: TPaintBox
        Left = 8
        Top = 44
        Width = 282
        Height = 590
        AlignWithMargins = True
        Margins.Left = 8
        Margins.Top = 44
        Margins.Right = 8
        Margins.Bottom = 8
        Align = alClient
        OnPaint = PaintPolicyPaint
      end
    end
    object PanelLeft: TPanel
      Left = 16
      Top = 8
      Width = 1022
      Height = 642
      AlignWithMargins = True
      Margins.Left = 16
      Margins.Top = 8
      Margins.Right = 0
      Margins.Bottom = 12
      Align = alClient
      BevelOuter = bvNone
      Color = 15922165
      ParentBackground = False
      ParentColor = False
      TabOrder = 1
      object PanelLife: TPanel
        Left = 0
        Top = 0
        Width = 1022
        Height = 360
        Align = alTop
        BevelOuter = bvNone
        Color = 2562837
        ParentBackground = False
        ParentColor = False
        TabOrder = 0
        object LblLifeTitle: TLabel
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
        object LblLifeTag: TLabel
          Left = 700
          Top = 16
          Width = 306
          Height = 20
          Anchors = [akTop, akRight]
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = 12632256
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
          Alignment = taRightJustify
        end
        object PaintLife: TPaintBox
          Left = 8
          Top = 44
          Width = 1006
          Height = 308
          AlignWithMargins = True
          Margins.Left = 8
          Margins.Top = 44
          Margins.Right = 8
          Margins.Bottom = 8
          Align = alClient
          OnPaint = PaintLifePaint
        end
      end
      object PanelRate: TPanel
        Left = 0
        Top = 368
        Width = 1022
        Height = 274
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
        object LblRateTitle: TLabel
          Left = 16
          Top = 12
          Width = 260
          Height = 24
          Caption = '--'
          Font.Charset = GB2312_CHARSET
          Font.Color = clWhite
          Font.Height = -19
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object PaintRate: TPaintBox
          Left = 8
          Top = 44
          Width = 1006
          Height = 222
          AlignWithMargins = True
          Margins.Left = 8
          Margins.Top = 44
          Margins.Right = 8
          Margins.Bottom = 8
          Align = alClient
          OnPaint = PaintRatePaint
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
