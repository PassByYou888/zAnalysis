object LineForm: TLineForm
  Left = 0
  Top = 0
  Caption = '464 '#39564#24067#21534#21520#65306#19968#26465#32447#30340#20687#32032#39044#31639
  ClientHeight = 900
  ClientWidth = 1360
  Color = 1708302
  Font.Charset = GB2312_CHARSET
  Font.Color = 16445675
  Font.Height = -12
  Font.Name = 'Microsoft YaHei UI'
  Font.Style = []
  KeyPreview = True
  Position = poScreenCenter
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  OnKeyDown = FormKeyDown
  OnResize = FormResize
  TextHeight = 16
  object pnlHead: TPanel
    Left = 0
    Top = 0
    Width = 1360
    Height = 66
    Align = alTop
    BevelOuter = bvNone
    Color = 1708302
    ParentBackground = False
    ParentColor = False
    TabOrder = 0
    object lblTitle: TLabel
      Left = 20
      Top = 12
      Width = 420
      Height = 28
      Caption = '464 '#39564#24067#21534#21520#65306#19968#26465#32447#27599#31186#32473#27599#20010#20687#32032#22810#23569#26102#38388
      Font.Charset = GB2312_CHARSET
      Font.Color = 16445675
      Font.Height = -19
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      AutoSize = False
      ParentFont = False
      Transparent = True
    end
    object lblSub: TLabel
      Left = 20
      Top = 43
      Width = 620
      Height = 15
      Caption = #39044#31639#12289#26412#26426#23454#27979#12289#20061#27573#20998#24067#12289#20999#26465#20195#20215#12289#24067#36895#25442#31639#65307#25152#26377#25968#23383#37117#26159#26412#26426#21551#21160#26102#27979#20986#26469#30340
      Font.Charset = GB2312_CHARSET
      Font.Color = 12890275
      Font.Height = -11
      Font.Name = 'Microsoft YaHei UI'
      AutoSize = False
      ParentFont = False
      Transparent = True
    end
    object lblBudget: TLabel
      Left = 900
      Top = 20
      Width = 440
      Height = 22
      Alignment = taRightJustify
      Anchors = [akTop, akRight]
      Caption = #39044#31639' 137 Mpx/s'
      Font.Charset = GB2312_CHARSET
      Font.Color = 16757951
      Font.Height = -15
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      AutoSize = False
      ParentFont = False
      Transparent = True
    end
  end
  object pnlRail: TPanel
    Left = 0
    Top = 66
    Width = 168
    Height = 754
    Align = alLeft
    BevelOuter = bvNone
    Color = 2562325
    ParentBackground = False
    ParentColor = False
    TabOrder = 1
    object pnlRailFoot: TPanel
      Left = 0
      Top = 594
      Width = 168
      Height = 160
      Align = alBottom
      BevelOuter = bvNone
      Color = 2562325
      ParentBackground = False
      ParentColor = False
      TabOrder = 0
      object btnSavePage: TButton
        Left = 14
        Top = 8
        Width = 140
        Height = 28
        Caption = #23384#26412#39029' PNG'
        TabOrder = 0
        OnClick = btnSavePageClick
      end
      object btnSaveAll: TButton
        Left = 14
        Top = 44
        Width = 140
        Height = 28
        Caption = #23384#20116#39029' PNG'
        TabOrder = 1
        OnClick = btnSaveAllClick
      end
      object btnAbout: TButton
        Left = 14
        Top = 96
        Width = 140
        Height = 28
        Caption = #36825#20010#28436#31034#35762#20160#20040
        TabOrder = 2
        OnClick = btnAboutClick
      end
    end
  end
  object pnlKpi: TPanel
    Left = 0
    Top = 820
    Width = 1360
    Height = 80
    Align = alBottom
    BevelOuter = bvNone
    Color = 2562325
    ParentBackground = False
    ParentColor = False
    TabOrder = 2
    object k1: TPanel
      Left = 12
      Top = 12
      Width = 260
      Height = 54
      BevelOuter = bvNone
      Color = 2562325
      ParentBackground = False
      ParentColor = False
      TabOrder = 0
      object lblK1Cap: TLabel
        Left = 0
        Top = 0
        Width = 200
        Height = 14
        Caption = #39044#31639#65288'100 m/min'#183'8K'#183'0.1 mm/px'#65289
        Font.Charset = GB2312_CHARSET
        Font.Color = 12890275
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        AutoSize = False
        ParentFont = False
        Transparent = True
      end
      object lblK1Val: TLabel
        Left = 0
        Top = 18
        Width = 140
        Height = 30
        Caption = '137 Mpx/s'
        Font.Charset = GB2312_CHARSET
        Font.Color = 16445675
        Font.Height = -23
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        AutoSize = False
        ParentFont = False
        Transparent = True
      end
    end
    object k2: TPanel
      Left = 280
      Top = 12
      Width = 260
      Height = 54
      BevelOuter = bvNone
      Color = 2562325
      ParentBackground = False
      ParentColor = False
      TabOrder = 1
      object lblK2Cap: TLabel
        Left = 0
        Top = 0
        Width = 200
        Height = 14
        Caption = '8192x224 '#25972#27573#183#19968#27425#36807
        Font.Charset = GB2312_CHARSET
        Font.Color = 12890275
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        AutoSize = False
        ParentFont = False
        Transparent = True
      end
      object lblK2Val: TLabel
        Left = 0
        Top = 18
        Width = 120
        Height = 30
        Caption = '4797 ms'
        Font.Charset = GB2312_CHARSET
        Font.Color = 16445675
        Font.Height = -23
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        AutoSize = False
        ParentFont = False
        Transparent = True
      end
    end
    object k3: TPanel
      Left = 548
      Top = 12
      Width = 260
      Height = 54
      BevelOuter = bvNone
      Color = 2562325
      ParentBackground = False
      ParentColor = False
      TabOrder = 2
      object lblK3Cap: TLabel
        Left = 0
        Top = 0
        Width = 200
        Height = 14
        Caption = '8192x224 '#20999#20843#26465#183#24182#34892
        Font.Charset = GB2312_CHARSET
        Font.Color = 12890275
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        AutoSize = False
        ParentFont = False
        Transparent = True
      end
      object lblK3Val: TLabel
        Left = 0
        Top = 18
        Width = 120
        Height = 30
        Caption = '2797 ms'
        Font.Charset = GB2312_CHARSET
        Font.Color = 16445675
        Font.Height = -23
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        AutoSize = False
        ParentFont = False
        Transparent = True
      end
    end
    object k4: TPanel
      Left = 816
      Top = 12
      Width = 260
      Height = 54
      BevelOuter = bvNone
      Color = 2562325
      ParentBackground = False
      ParentColor = False
      TabOrder = 3
      object lblK4Cap: TLabel
        Left = 0
        Top = 0
        Width = 200
        Height = 14
        Caption = #25240#25104#24067#36895#65288'8192 px '#19978#21315#27627#31859#65289
        Font.Charset = GB2312_CHARSET
        Font.Color = 12890275
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        AutoSize = False
        ParentFont = False
        Transparent = True
      end
      object lblK4Val: TLabel
        Left = 0
        Top = 18
        Width = 150
        Height = 30
        Caption = '0.5 m/min'
        Font.Charset = GB2312_CHARSET
        Font.Color = 16757951
        Font.Height = -23
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        AutoSize = False
        ParentFont = False
        Transparent = True
      end
    end
    object k5: TPanel
      Left = 1084
      Top = 12
      Width = 260
      Height = 54
      BevelOuter = bvNone
      Color = 2562325
      ParentBackground = False
      ParentColor = False
      TabOrder = 4
      object lblK5Cap: TLabel
        Left = 0
        Top = 0
        Width = 200
        Height = 14
        Caption = #31163#39044#31639#36824#24046
        Font.Charset = GB2312_CHARSET
        Font.Color = 12890275
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        AutoSize = False
        ParentFont = False
        Transparent = True
      end
      object lblK5Val: TLabel
        Left = 0
        Top = 18
        Width = 120
        Height = 30
        Caption = '207'#215
        Font.Charset = GB2312_CHARSET
        Font.Color = 8503551
        Font.Height = -23
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        AutoSize = False
        ParentFont = False
        Transparent = True
      end
    end
  end
  object pnlBody: TPanel
    Left = 168
    Top = 66
    Width = 1192
    Height = 754
    Align = alClient
    BevelOuter = bvNone
    Color = 1708302
    ParentBackground = False
    ParentColor = False
    TabOrder = 3
    object pbContent: TPaintBox
      Left = 12
      Top = 12
      Width = 1168
      Height = 560
      OnPaint = pbContentPaint
    end
  end
end

