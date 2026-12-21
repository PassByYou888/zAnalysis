object FabForm: TFabForm
  Left = 0
  Top = 0
  Caption = '463 '#24067#26009#34920#38754#30133#28857' '#183' '#20845#39029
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
  object pnlTop: TPanel
    Left = 0
    Top = 0
    Width = 1360
    Height = 64
    Align = alTop
    BevelOuter = bvNone
    Color = 1708302
    ParentBackground = False
    ParentColor = False
    TabOrder = 0
    object lblTitle: TLabel
      Left = 24
      Top = 12
      Width = 420
      Height = 28
      Caption = '463 '#24067#26009#34920#38754#30133#28857#65306#20116#21313#20010#34892#35805#65292#21387#25104#20843#20010#29289#29702#37327
      Font.Charset = GB2312_CHARSET
      Font.Color = 16445675
      Font.Height = -19
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
      Transparent = True
    end
    object lblSub: TLabel
      Left = 24
      Top = 42
      Width = 560
      Height = 15
      Caption = '10 '#24352#30495#23454#24067#38754#29031#29255' '#183' 8 '#26063#31639#23376' '#183' '#19968#22871#24120#25968' '#183' '#25968#23383#20840#37096#30001#26412#31243#24207#21551#21160#26102#31639#20986
      Font.Charset = GB2312_CHARSET
      Font.Color = 12890275
      Font.Height = -11
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
      Transparent = True
    end
    object pnlPages: TPanel
      Left = 740
      Top = 0
      Width = 470
      Height = 64
      Anchors = [akTop, akRight]
      BevelOuter = bvNone
      Color = 1708302
      ParentBackground = False
      ParentColor = False
      TabOrder = 0
      object btnPrev: TSpeedButton
        Left = 396
        Top = 19
        Width = 26
        Height = 26
        Caption = '<'
        Flat = True
        Font.Charset = GB2312_CHARSET
        Font.Color = 16445675
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
        OnClick = btnPrevClick
      end
      object btnNext: TSpeedButton
        Left = 428
        Top = 19
        Width = 26
        Height = 26
        Caption = '>'
        Flat = True
        Font.Charset = GB2312_CHARSET
        Font.Color = 16445675
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
        OnClick = btnNextClick
      end
    end
  end
  object pnlKpi: TPanel
    Left = 0
    Top = 64
    Width = 1360
    Height = 86
    Align = alTop
    BevelOuter = bvNone
    Color = 2562325
    ParentBackground = False
    ParentColor = False
    TabOrder = 1
    object k1: TPanel
      Left = 12
      Top = 10
      Width = 322
      Height = 62
      BevelOuter = bvNone
      Color = 2562325
      ParentBackground = False
      ParentColor = False
      TabOrder = 0
      object lblK1Cap: TLabel
        Left = 0
        Top = 0
        Width = 170
        Height = 15
        Caption = #20116#22359#24067' '#183' '#26893#20837#27934#26816#20986
        Font.Charset = GB2312_CHARSET
        Font.Color = 12890275
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
        Transparent = True
      end
      object lblK1Val: TLabel
        Left = 0
        Top = 18
        Width = 90
        Height = 33
        Caption = '5 / 6'
        Font.Charset = GB2312_CHARSET
        Font.Color = 16445675
        Font.Height = -25
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
        Transparent = True
      end
    end
    object k2: TPanel
      Left = 342
      Top = 10
      Width = 322
      Height = 62
      BevelOuter = bvNone
      Color = 2562325
      ParentBackground = False
      ParentColor = False
      TabOrder = 1
      object lblK2Cap: TLabel
        Left = 0
        Top = 0
        Width = 210
        Height = 15
        Caption = #25972#24103#35777#25454#31215#20998#65288#22235#20998#21046#21475#24452#65289
        Font.Charset = GB2312_CHARSET
        Font.Color = 12890275
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
        Transparent = True
      end
      object lblK2Val: TLabel
        Left = 0
        Top = 18
        Width = 70
        Height = 33
        Caption = '24'
        Font.Charset = GB2312_CHARSET
        Font.Color = 16445675
        Font.Height = -25
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
        Transparent = True
      end
    end
    object k3: TPanel
      Left = 672
      Top = 10
      Width = 322
      Height = 62
      BevelOuter = bvNone
      Color = 2562325
      ParentBackground = False
      ParentColor = False
      TabOrder = 2
      object lblK3Cap: TLabel
        Left = 0
        Top = 0
        Width = 190
        Height = 15
        Caption = #20116#22359#24178#20928#24067#35823#25253#21512#35745
        Font.Charset = GB2312_CHARSET
        Font.Color = 12890275
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
        Transparent = True
      end
      object lblK3Val: TLabel
        Left = 0
        Top = 18
        Width = 50
        Height = 33
        Caption = '9'
        Font.Charset = GB2312_CHARSET
        Font.Color = 16445675
        Font.Height = -25
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
        Transparent = True
      end
    end
    object k4: TPanel
      Left = 1002
      Top = 10
      Width = 322
      Height = 62
      BevelOuter = bvNone
      Color = 2562325
      ParentBackground = False
      ParentColor = False
      TabOrder = 3
      object lblK4Cap: TLabel
        Left = 0
        Top = 0
        Width = 220
        Height = 15
        Caption = #21333#24103#32791#26102' 800x533 '#183' '#32431' CPU'
        Font.Charset = GB2312_CHARSET
        Font.Color = 12890275
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
        Transparent = True
      end
      object lblK4Val: TLabel
        Left = 0
        Top = 18
        Width = 130
        Height = 33
        Caption = '1094 ms'
        Font.Charset = GB2312_CHARSET
        Font.Color = 16445675
        Font.Height = -25
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
        Transparent = True
      end
    end
  end
  object pnlBottom: TPanel
    Left = 0
    Top = 860
    Width = 1360
    Height = 40
    Align = alBottom
    BevelOuter = bvNone
    Color = 2562325
    ParentBackground = False
    ParentColor = False
    TabOrder = 2
    object lblStatus: TLabel
      Left = 24
      Top = 12
      Width = 340
      Height = 15
      Caption = #23601#32490
      Font.Charset = GB2312_CHARSET
      Font.Color = 12890275
      Font.Height = -11
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
      Transparent = True
    end
    object btnSavePage: TButton
      Anchors = [akTop, akRight]
      Left = 996
      Top = 7
      Width = 104
      Height = 26
      Caption = #23384#26412#39029' PNG'
      TabOrder = 0
      OnClick = btnSavePageClick
    end
    object btnSaveAll: TButton
      Anchors = [akTop, akRight]
      Left = 1106
      Top = 7
      Width = 104
      Height = 26
      Caption = #23384#20845#39029' PNG'
      TabOrder = 1
      OnClick = btnSaveAllClick
    end
    object btnAbout: TButton
      Anchors = [akTop, akRight]
      Left = 1216
      Top = 7
      Width = 120
      Height = 26
      Caption = #36825#20010#28436#31034#35762#20160#20040
      TabOrder = 2
      OnClick = btnAboutClick
    end
  end
  object pnlBody: TPanel
    Left = 0
    Top = 150
    Width = 1360
    Height = 710
    Align = alClient
    BevelOuter = bvNone
    BorderWidth = 16
    Color = 1708302
    ParentBackground = False
    ParentColor = False
    TabOrder = 3
    object pbContent: TPaintBox
      Left = 16
      Top = 16
      Width = 1328
      Height = 678
      Align = alClient
      OnPaint = pbContentPaint
    end
  end
end

