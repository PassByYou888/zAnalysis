object GradeForm: TGradeForm
  Left = 0
  Top = 0
  Position = poScreenCenter
  Caption = '10 张皮裁片 · 360 个视场：粒面与色差读成四分制'
  ClientHeight = 1000
  ClientWidth = 1600
  Color = 1974824
  Font.Charset = GB2312_CHARSET
  Font.Color = 15986150
  Font.Height = -13
  Font.Name = 'Microsoft YaHei UI'
  Font.Style = []
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  OnResize = FormResize
  object pnlTop: TPanel
    Left = 0
    Top = 0
    Width = 1600
    Height = 100
    Align = alTop
    BevelOuter = bvNone
    Color = 1974824
    TabOrder = 0
    object lblKicker: TLabel
      Left = 24
      Top = 8
      Width = 900
      Height = 17
      Caption = '皮革裁片 · 皮革工段 · 三路四分制'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object lblTitle: TLabel
      Left = 24
      Top = 26
      Width = 1000
      Height = 34
      Caption = '10 张皮裁片 · 360 个视场：粒面与色差读成四分制'
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -24
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblSub: TLabel
      Left = 24
      Top = 70
      Width = 1100
      Height = 19
      Caption = '每张切成 6×6 视场；R1 固定阈值 / R2 稳健阈值 / R3 四分制复核'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object lblPage: TLabel
      Left = 1200
      Top = 22
      Width = 376
      Height = 26
      Alignment = taRightJustify
      Caption = 'PAGE 1 / 5'
      Font.Charset = GB2312_CHARSET
      Font.Color = 12964175
      Font.Height = -19
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblDeck: TLabel
      Left = 1200
      Top = 52
      Width = 376
      Height = 17
      Alignment = taRightJustify
      Caption = '436 leather'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
  end
  object pnlKpi: TPanel
    Left = 0
    Top = 100
    Width = 1600
    Height = 96
    Align = alTop
    BevelOuter = bvNone
    Color = 1974824
    TabOrder = 1
    object pnlB1: TPanel
      Left = 24
      Top = 10
      Width = 4
      Height = 46
      BevelOuter = bvNone
      Color = 12964175
      TabOrder = 0
    end
    object lblK1v: TLabel
      Left = 38
      Top = 6
      Width = 140
      Height = 34
      Caption = '9'
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -27
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblK1c: TLabel
      Left = 38
      Top = 48
      Width = 220
      Height = 17
      Caption = '样张（张）'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object pnlB2: TPanel
      Left = 300
      Top = 10
      Width = 4
      Height = 46
      BevelOuter = bvNone
      Color = 8044643
      TabOrder = 1
    end
    object lblK2v: TLabel
      Left = 314
      Top = 6
      Width = 140
      Height = 34
      Caption = '3'
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -27
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblK2c: TLabel
      Left = 314
      Top = 48
      Width = 220
      Height = 17
      Caption = '视场（6×6）'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object pnlB3: TPanel
      Left = 576
      Top = 10
      Width = 4
      Height = 46
      BevelOuter = bvNone
      Color = 4169954
      TabOrder = 2
    end
    object lblK3v: TLabel
      Left = 590
      Top = 6
      Width = 240
      Height = 34
      Caption = '104,850'
      Font.Charset = GB2312_CHARSET
      Font.Color = 4169954
      Font.Height = -27
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblK3c: TLabel
      Left = 590
      Top = 48
      Width = 240
      Height = 17
      Caption = '分 / 百视场'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object pnlB4: TPanel
      Left = 852
      Top = 10
      Width = 4
      Height = 46
      BevelOuter = bvNone
      Color = 10852491
      TabOrder = 3
    end
    object lblK4v: TLabel
      Left = 866
      Top = 6
      Width = 260
      Height = 34
      Caption = '-'
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -27
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblK4c: TLabel
      Left = 866
      Top = 48
      Width = 240
      Height = 17
      Caption = '最差一张'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
  end
  object pnlFooter: TPanel
    Left = 0
    Top = 968
    Width = 1600
    Height = 32
    Align = alBottom
    BevelOuter = bvNone
    Color = 1974824
    TabOrder = 2
    object lblFoot: TLabel
      Left = 24
      Top = 8
      Width = 900
      Height = 17
      Caption = '四分制：单个视场最高 4 分，分/百视场 = 总扣分 ÷ 视场数 × 100'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object lblFootR: TLabel
      Left = 900
      Top = 8
      Width = 676
      Height = 17
      Alignment = taRightJustify
      Caption = '-'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
  end
  object pnlRight: TPanel
    Left = 1240
    Top = 196
    Width = 360
    Height = 772
    Align = alRight
    BevelOuter = bvNone
    Color = 1974824
    TabOrder = 3
    object btnP1: TButton
      Left = 12
      Top = 4
      Width = 336
      Height = 28
      Caption = 'R1'
      TabOrder = 0
      OnClick = btnPageClick
      Tag = 1
    end
    object btnP2: TButton
      Left = 12
      Top = 34
      Width = 336
      Height = 28
      Caption = 'R2'
      TabOrder = 1
      OnClick = btnPageClick
      Tag = 2
    end
    object btnP3: TButton
      Left = 12
      Top = 64
      Width = 336
      Height = 28
      Caption = 'R3'
      TabOrder = 2
      OnClick = btnPageClick
      Tag = 3
    end
    object btnP4: TButton
      Left = 12
      Top = 94
      Width = 336
      Height = 28
      Caption = 'R4'
      TabOrder = 3
      OnClick = btnPageClick
      Tag = 4
    end
    object btnP5: TButton
      Left = 12
      Top = 124
      Width = 336
      Height = 28
      Caption = 'R5'
      TabOrder = 4
      OnClick = btnPageClick
      Tag = 5
    end
    object btnP6: TButton
      Left = 12
      Top = 154
      Width = 336
      Height = 28
      Caption = 'R6'
      TabOrder = 5
      OnClick = btnPageClick
      Tag = 6
    end
    object btnP7: TButton
      Left = 12
      Top = 184
      Width = 336
      Height = 28
      Caption = 'R7'
      TabOrder = 6
      OnClick = btnPageClick
      Tag = 7
    end
    object btnP8: TButton
      Left = 12
      Top = 214
      Width = 336
      Height = 28
      Caption = 'R8'
      TabOrder = 7
      OnClick = btnPageClick
      Tag = 8
    end
    object btnP9: TButton
      Left = 12
      Top = 244
      Width = 336
      Height = 28
      Caption = 'R9'
      TabOrder = 8
      OnClick = btnPageClick
      Tag = 9
    end
    object btnP10: TButton
      Left = 12
      Top = 274
      Width = 336
      Height = 28
      Caption = 'R10'
      TabOrder = 9
      OnClick = btnPageClick
      Tag = 10
    end
    object lblDetCap: TLabel
      Left = 12
      Top = 312
      Width = 336
      Height = 17
      Caption = '明细（滚动查看全部项）'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object sgDetail: TStringGrid
      Left = 12
      Top = 332
      Width = 336
      Height = 150
      Anchors = [akLeft, akTop, akRight]
      Color = 2435633
      ColCount = 3
      DefaultRowHeight = 22
      FixedColor = 2435633
      FixedCols = 0
      RowCount = 2
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      Options = [goVertLine, goHorzLine, goRangeSelect]
      ParentFont = False
      TabOrder = 10
      OnDrawCell = sgDetailDrawCell
    end
    object lblMemoCap: TLabel
      Left = 12
      Top = 490
      Width = 336
      Height = 17
      Caption = '口径结论'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object memoConc: TMemo
      Left = 12
      Top = 510
      Width = 336
      Height = 100
      Anchors = [akLeft, akTop, akRight]
      BorderStyle = bsNone
      Color = 2435633
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      Lines.Strings = ('-')
      ParentFont = False
      ScrollBars = ssVertical
      TabOrder = 11
    end
    object btnCsv: TButton
      Left = 12
      Top = 620
      Width = 160
      Height = 32
      Anchors = [akLeft, akBottom]
      Caption = '导出读数（CSV）'
      TabOrder = 12
      OnClick = btnCsvClick
    end
    object btnLedger: TButton
      Left = 188
      Top = 620
      Width = 160
      Height = 32
      Anchors = [akLeft, akBottom, akRight]
      Caption = '写入台账'
      TabOrder = 13
      OnClick = btnLedgerClick
    end
  end
  object pnlBody: TPanel
    Left = 0
    Top = 196
    Width = 1240
    Height = 772
    Align = alClient
    BevelOuter = bvNone
    Color = 1974824
    TabOrder = 4
    object pnlP1: TPanel
      Left = 0
      Top = 0
      Width = 1240
      Height = 772
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      TabOrder = 0
      object pnlP1Top: TPanel
        Left = 0
        Top = 0
        Width = 1240
        Height = 44
        Align = alTop
        BevelOuter = bvNone
        Color = 1974824
        TabOrder = 0
        object lblCap1: TLabel
          Left = 16
          Top = 12
          Width = 600
          Height = 19
      Caption = '10 张样张 · 每张 36 视场（6×6）· 分数越高越可疑'
          Font.Charset = GB2312_CHARSET
          Font.Color = 15986150
          Font.Height = -13
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
      end
      object pbWall: TPaintBox
        Left = 0
        Top = 44
        Width = 1240
        Height = 728
        Align = alClient
        OnPaint = pbWallPaint
      end
    end
    object pnlRoute: TPanel
      Left = 0
      Top = 0
      Width = 1240
      Height = 772
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      TabOrder = 1
      Visible = False
      object pnlRTop: TPanel
        Left = 0
        Top = 0
        Width = 1240
        Height = 112
        Align = alTop
        BevelOuter = bvNone
        Color = 1974824
        TabOrder = 0
        object pnlRBar: TPanel
          Left = 16
          Top = 12
          Width = 4
          Height = 46
          BevelOuter = bvNone
          Color = 12964175
          TabOrder = 0
        end
        object lblRTitle: TLabel
          Left = 28
          Top = 8
          Width = 700
          Height = 26
          Caption = 'R1 一条口径'
          Font.Charset = GB2312_CHARSET
          Font.Color = 15986150
          Font.Height = -19
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object lblRSub: TLabel
          Left = 28
          Top = 42
          Width = 1120
          Height = 38
          Caption = '-'
          Font.Charset = GB2312_CHARSET
          Font.Color = 10852491
          Font.Height = -12
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
          AutoSize = False
      WordWrap = True
        end
        object lblRTag: TLabel
          Left = 28
          Top = 84
          Width = 500
          Height = 17
          Caption = '-'
          Font.Charset = GB2312_CHARSET
          Font.Color = 8044643
          Font.Height = -12
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
      end
      object pnlRMain: TPanel
        Left = 0
        Top = 112
        Width = 1240
        Height = 660
        Align = alClient
        BevelOuter = bvNone
        Color = 1974824
        TabOrder = 1
        object sgRoute: TStringGrid
          Left = 16
          Top = 4
          Width = 620
          Height = 640
          Anchors = [akLeft, akTop, akBottom]
          Color = 2435633
          ColCount = 5
          DefaultRowHeight = 26
          FixedColor = 2435633
          FixedCols = 0
          RowCount = 2
          Font.Charset = GB2312_CHARSET
          Font.Color = 15986150
          Font.Height = -12
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          Options = [goVertLine, goHorzLine, goRangeSelect]
          ParentFont = False
          TabOrder = 0
          OnDrawCell = sgRouteDrawCell
        end
        object pbRoute: TPaintBox
          Left = 652
          Top = 4
          Width = 572
          Height = 640
          Anchors = [akLeft, akTop, akRight, akBottom]
          OnPaint = pbRoutePaint
        end
      end
    end
    object pnlP5: TPanel
      Left = 0
      Top = 0
      Width = 1240
      Height = 772
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      TabOrder = 2
      Visible = False
      object pnl5Top: TPanel
        Left = 0
        Top = 0
        Width = 1240
        Height = 76
        Align = alTop
        BevelOuter = bvNone
        Color = 1974824
        TabOrder = 0
        object lbl5Title: TLabel
          Left = 16
          Top = 8
          Width = 1000
          Height = 24
          Caption = '这一轮该动谁'
          Font.Charset = GB2312_CHARSET
          Font.Color = 15986150
          Font.Height = -17
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object lbl5Sub: TLabel
          Left = 16
          Top = 40
          Width = 1120
          Height = 38
          Caption = '-'
          Font.Charset = GB2312_CHARSET
          Font.Color = 10852491
          Font.Height = -12
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
          AutoSize = False
      WordWrap = True
        end
      end
      object pnlT1: TPanel
        Left = 0
        Top = 76
        Width = 1240
        Height = 76
        Align = alTop
        BevelOuter = bvNone
        Color = 2435633
        TabOrder = 1
        object lblT1code: TLabel
          Left = 18
          Top = 10
          Width = 300
          Height = 21
          Caption = 'P0000'
          Font.Charset = GB2312_CHARSET
          Font.Color = 4169954
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object lblT1meta: TLabel
          Left = 18
          Top = 40
          Width = 700
          Height = 17
          Caption = '-'
          Font.Charset = GB2312_CHARSET
          Font.Color = 10852491
          Font.Height = -12
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object lblT1act: TLabel
          Left = 700
          Top = 14
          Width = 300
          Height = 19
          Caption = '-'
          Font.Charset = GB2312_CHARSET
          Font.Color = 15986150
          Font.Height = -13
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object lblT1amt: TLabel
          Left = 1030
          Top = 10
          Width = 180
          Height = 21
          Alignment = taRightJustify
          Caption = '-'
          Font.Charset = GB2312_CHARSET
          Font.Color = 4169954
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
      end
      object pnlT2: TPanel
        Left = 0
        Top = 152
        Width = 1240
        Height = 76
        Align = alTop
        BevelOuter = bvNone
        Color = 2435633
        TabOrder = 2
        object lblT2code: TLabel
          Left = 18
          Top = 10
          Width = 300
          Height = 21
          Caption = 'P0000'
          Font.Charset = GB2312_CHARSET
          Font.Color = 4169954
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object lblT2meta: TLabel
          Left = 18
          Top = 40
          Width = 700
          Height = 17
          Caption = '-'
          Font.Charset = GB2312_CHARSET
          Font.Color = 10852491
          Font.Height = -12
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object lblT2act: TLabel
          Left = 700
          Top = 14
          Width = 300
          Height = 19
          Caption = '-'
          Font.Charset = GB2312_CHARSET
          Font.Color = 15986150
          Font.Height = -13
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object lblT2amt: TLabel
          Left = 1030
          Top = 10
          Width = 180
          Height = 21
          Alignment = taRightJustify
          Caption = '-'
          Font.Charset = GB2312_CHARSET
          Font.Color = 4169954
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
      end
      object pnlT3: TPanel
        Left = 0
        Top = 228
        Width = 1240
        Height = 76
        Align = alTop
        BevelOuter = bvNone
        Color = 2435633
        TabOrder = 3
        object lblT3code: TLabel
          Left = 18
          Top = 10
          Width = 300
          Height = 21
          Caption = 'P0000'
          Font.Charset = GB2312_CHARSET
          Font.Color = 4169954
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object lblT3meta: TLabel
          Left = 18
          Top = 40
          Width = 700
          Height = 17
          Caption = '-'
          Font.Charset = GB2312_CHARSET
          Font.Color = 10852491
          Font.Height = -12
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object lblT3act: TLabel
          Left = 700
          Top = 14
          Width = 300
          Height = 19
          Caption = '-'
          Font.Charset = GB2312_CHARSET
          Font.Color = 15986150
          Font.Height = -13
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object lblT3amt: TLabel
          Left = 1030
          Top = 10
          Width = 180
          Height = 21
          Alignment = taRightJustify
          Caption = '-'
          Font.Charset = GB2312_CHARSET
          Font.Color = 4169954
          Font.Height = -15
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
      end
      object pnlSum: TPanel
        Left = 0
        Top = 304
        Width = 1240
        Height = 150
        Align = alTop
        BevelOuter = bvNone
        Color = 2435633
        TabOrder = 4
        object lblSumV: TLabel
          Left = 24
          Top = 14
          Width = 240
          Height = 40
          Caption = '-'
          Font.Charset = GB2312_CHARSET
          Font.Color = 15986150
          Font.Height = -30
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object lblSumC: TLabel
          Left = 24
          Top = 62
          Width = 240
          Height = 17
          Caption = '-'
          Font.Charset = GB2312_CHARSET
          Font.Color = 10852491
          Font.Height = -12
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object lblTkV: TLabel
          Left = 320
          Top = 14
          Width = 200
          Height = 40
          Caption = '-'
          Font.Charset = GB2312_CHARSET
          Font.Color = 4169954
          Font.Height = -30
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object lblTkC: TLabel
          Left = 320
          Top = 62
          Width = 240
          Height = 17
          Caption = '-'
          Font.Charset = GB2312_CHARSET
          Font.Color = 10852491
          Font.Height = -12
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object lblWorstV: TLabel
          Left = 616
          Top = 14
          Width = 320
          Height = 40
          Caption = '-'
          Font.Charset = GB2312_CHARSET
          Font.Color = 15986150
          Font.Height = -30
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
        end
        object lblWorstC: TLabel
          Left = 616
          Top = 62
          Width = 320
          Height = 17
          Caption = '-'
          Font.Charset = GB2312_CHARSET
          Font.Color = 10852491
          Font.Height = -12
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
        object lblLedLine: TLabel
          Left = 24
          Top = 100
          Width = 1180
          Height = 19
          Caption = '-'
          Font.Charset = GB2312_CHARSET
          Font.Color = 10852491
          Font.Height = -12
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
      end
      object lblLedCap: TLabel
        Left = 16
        Top = 462
        Width = 600
        Height = 17
        Caption = '台账对照（上一轮 → 本轮）'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object sgLedger: TStringGrid
        Left = 16
        Top = 484
        Width = 1208
        Height = 280
        Anchors = [akLeft, akTop, akRight, akBottom]
        Color = 2435633
        ColCount = 3
        DefaultRowHeight = 24
        FixedColor = 2435633
        FixedCols = 0
        RowCount = 2
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        Options = [goVertLine, goHorzLine, goRangeSelect]
        ParentFont = False
        TabOrder = 5
        OnDrawCell = sgDetailDrawCell
      end
    end
  end
end
