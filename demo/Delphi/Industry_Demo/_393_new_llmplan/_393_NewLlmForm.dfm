object NewLlmForm: TNewLlmForm
  Left = 0
  Top = 0
  Caption = '393 大模型省钱排班'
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
      Top = 10
      Width = 900
      Height = 17
      Caption = '大模型排班 · 阶梯价 + 缓存 + 空闲价'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object lblTitle: TLabel
      Left = 24
      Top = 28
      Width = 1000
      Height = 32
      Caption = '500 元/月 · 四档模型：把硬活留给人肉审核，把批量交给夜间价'
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -23
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblSub: TLabel
      Left = 24
      Top = 70
      Width = 1120
      Height = 19
      Caption = '每天 10 小时 · 30 天 · 缓存命中 35% · 夜间占比 40%'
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
      Caption = 'PAGE 1 / 4'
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
      Caption = '393 new llmplan · rebuilt'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
  end
  object pnlInput: TPanel
    Left = 0
    Top = 100
    Width = 1600
    Height = 64
    Align = alTop
    BevelOuter = bvNone
    Color = 2435633
    TabOrder = 1
    object lblInCap: TLabel
      Left = 24
      Top = 22
      Width = 80
      Height = 17
      Caption = '预算 元/月'
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object edBudget: TEdit
      Left = 112
      Top = 18
      Width = 96
      Height = 26
      Color = 1974824
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -14
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
      TabOrder = 0
      Text = '500'
      OnKeyPress = edBudgetKeyPress
    end
    object lblInH: TLabel
      Left = 228
      Top = 22
      Width = 56
      Height = 17
      Caption = '每天小时'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object edHours: TEdit
      Left = 290
      Top = 18
      Width = 52
      Height = 26
      Color = 1974824
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -14
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
      TabOrder = 1
      Text = '10'
      OnKeyPress = edBudgetKeyPress
    end
    object lblInD: TLabel
      Left = 358
      Top = 22
      Width = 28
      Height = 17
      Caption = '天数'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object edDays: TEdit
      Left = 392
      Top = 18
      Width = 52
      Height = 26
      Color = 1974824
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -14
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
      TabOrder = 2
      Text = '30'
      OnKeyPress = edBudgetKeyPress
    end
    object lblInC: TLabel
      Left = 460
      Top = 22
      Width = 70
      Height = 17
      Caption = '缓存命中 %'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object edCache: TEdit
      Left = 538
      Top = 18
      Width = 52
      Height = 26
      Color = 1974824
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -14
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
      TabOrder = 3
      Text = '35'
      OnKeyPress = edBudgetKeyPress
    end
    object lblInN: TLabel
      Left = 606
      Top = 22
      Width = 56
      Height = 17
      Caption = '夜间 %'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object edNight: TEdit
      Left = 668
      Top = 18
      Width = 52
      Height = 26
      Color = 1974824
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -14
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
      TabOrder = 4
      Text = '40'
      OnKeyPress = edBudgetKeyPress
    end
    object btnCalc: TButton
      Left = 744
      Top = 16
      Width = 120
      Height = 32
      Caption = '算方案'
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -14
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
      TabOrder = 5
      OnClick = btnCalcClick
    end
    object btnSheet: TButton
      Left = 872
      Top = 16
      Width = 152
      Height = 32
      Caption = '① 提示词 / ② 粘贴'
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
      TabOrder = 6
      OnClick = btnSheetClick
    end
    object lblInHint: TLabel
      Left = 1032
      Top = 24
      Width = 544
      Height = 17
      Alignment = taRightJustify
      Caption = '先点「价目表」把大模型的报价贴进来，再输预算算方案'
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
    Top = 164
    Width = 1600
    Height = 96
    Align = alTop
    BevelOuter = bvNone
    Color = 1974824
    TabOrder = 1
    object lblK1v: TLabel
      Left = 32
      Top = 8
      Width = 200
      Height = 34
      Caption = '500'
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -27
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblK1c: TLabel
      Left = 32
      Top = 50
      Width = 220
      Height = 17
      Caption = '预算（元 / 月）'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object lblK2v: TLabel
      Left = 316
      Top = 8
      Width = 220
      Height = 34
      Caption = '0.99'
      Font.Charset = GB2312_CHARSET
      Font.Color = 4169954
      Font.Height = -27
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblK2c: TLabel
      Left = 316
      Top = 50
      Width = 240
      Height = 17
      Caption = '方案混合单价（元 / M）'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object lblK3v: TLabel
      Left = 600
      Top = 8
      Width = 220
      Height = 34
      Caption = '6.97'
      Font.Charset = GB2312_CHARSET
      Font.Color = 8044643
      Font.Height = -27
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblK3c: TLabel
      Left = 600
      Top = 50
      Width = 240
      Height = 17
      Caption = '加权质量（目标 6.97）'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object lblK4v: TLabel
      Left = 884
      Top = 8
      Width = 240
      Height = 34
      Caption = '12.2%'
      Font.Charset = GB2312_CHARSET
      Font.Color = 12964175
      Font.Height = -27
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblK4c: TLabel
      Left = 884
      Top = 50
      Width = 260
      Height = 17
      Caption = '缓存带来的整单降幅'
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
      Caption = '期望成本按 2×16 点数值积分，不拿均价乘总量'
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
    Top = 260
    Width = 360
   Height = 708
    Align = alRight
    BevelOuter = bvNone
    Color = 1974824
    TabOrder = 3
    object btnP1: TButton
      Left = 12
      Top = 8
      Width = 336
      Height = 34
      Caption = '总览 · 钱花在哪'
      TabOrder = 0
      OnClick = btnPageClick
      Tag = 1
    end
    object btnP2: TButton
      Left = 12
      Top = 52
      Width = 336
      Height = 34
      Caption = '分工 · 四档怎么用'
      TabOrder = 1
      OnClick = btnPageClick
      Tag = 2
    end
    object btnP3: TButton
      Left = 12
      Top = 96
      Width = 336
      Height = 34
      Caption = '缓存与阶梯'
      TabOrder = 2
      OnClick = btnPageClick
      Tag = 3
    end
    object btnP4: TButton
      Left = 12
      Top = 140
      Width = 336
      Height = 34
      Caption = '闭环 · 方案与台账'
      TabOrder = 3
      OnClick = btnPageClick
      Tag = 4
    end
    object lblMemoCap: TLabel
      Left = 12
      Top = 188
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
      Top = 208
      Width = 336
      Height = 380
      Anchors = [akLeft, akTop, akRight, akBottom]
      BorderStyle = bsNone
      Color = 2435633
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      Lines.Strings = (
        '-')
      ParentFont = False
      ScrollBars = ssVertical
      TabOrder = 4
    end
    object btnCsv: TButton
      Left = 12
      Top = 620
      Width = 160
      Height = 32
      Anchors = [akLeft, akBottom]
      Caption = '导出读数（CSV）'
      TabOrder = 5
      OnClick = btnCsvClick
    end
    object btnLedger: TButton
      Left = 188
      Top = 620
      Width = 160
      Height = 32
      Anchors = [akLeft, akBottom, akRight]
      Caption = '写入台账'
      TabOrder = 6
      OnClick = btnLedgerClick
    end
  end
  object pnlBody: TPanel
    Left = 0
    Top = 260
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
     Height = 708
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      TabOrder = 0
      object lblCap1: TLabel
        Left = 16
        Top = 8
        Width = 800
        Height = 19
        Caption = '四档模型的月预算与占比：钱的形状就是分工的形状'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -13
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object pb1: TPaintBox
        Left = 0
        Top = 34
        Width = 1240
        Height = 738
        Align = alClient
        OnPaint = pb1Paint
      end
    end
    object pnlP2: TPanel
      Left = 0
      Top = 0
      Width = 1240
     Height = 708
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      TabOrder = 1
      Visible = False
      object lblRTitle: TLabel
        Left = 16
        Top = 8
        Width = 900
        Height = 26
        Caption = '分工 · 四档怎么用'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -19
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object lblRSub: TLabel
        Left = 16
        Top = 42
        Width = 1180
        Height = 20
        Caption = 's.t. 加权质量 ≥ 6.97；夜间占比在 20% 与 40% 之间；四档都在场'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object sgTiers: TStringGrid
        Left = 16
        Top = 74
        Width = 1180
        Height = 186
        Anchors = [akLeft, akTop, akRight]
        Color = 2435633
        ColCount = 6
        DefaultRowHeight = 30
        FixedColor = 2435633
        FixedCols = 0
        RowCount = 5
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        Options = [goVertLine, goHorzLine, goRangeSelect]
        ParentFont = False
        TabOrder = 0
        OnDrawCell = sgTiersDrawCell
      end
      object lblC2: TLabel
        Left = 16
        Top = 272
        Width = 700
        Height = 17
        Caption = '每档的日 token 吞吐（k tokens / 天）'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object pb2: TPaintBox
        Left = 16
        Top = 298
        Width = 1180
       Height = 388
        Anchors = [akLeft, akTop, akRight, akBottom]
        OnPaint = pb2Paint
      end
    end
    object pnlP3: TPanel
      Left = 0
      Top = 0
      Width = 1240
     Height = 708
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      TabOrder = 2
      Visible = False
      object lblC3: TLabel
        Left = 16
        Top = 8
        Width = 900
        Height = 26
        Caption = '缓存与阶梯的真实收益：命中率不是省钱的同义词'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -19
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object lblC3b: TLabel
        Left = 16
        Top = 42
        Width = 1180
        Height = 20
        Caption = 'Zipf-Mandelbrot(s=1.2,q=0.8) · 64 条前缀 LRU · 长度弹性含阶梯跳档'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object pb3: TPaintBox
        Left = 0
        Top = 74
        Width = 1240
        Height = 698
        Align = alClient
        OnPaint = pb3Paint
      end
    end
    object pnlP4: TPanel
      Left = 0
      Top = 0
      Width = 1240
     Height = 708
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      TabOrder = 3
      Visible = False
      object lblC4: TLabel
        Left = 16
        Top = 8
        Width = 900
        Height = 26
        Caption = '这一轮就这么排：四档份额 + 月预算 + 一条兜底'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -19
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object lblC4b: TLabel
        Left = 16
        Top = 42
        Width = 1180
        Height = 20
        Caption = '方案混合单价 0.99 元/M · 排名第 2 · 引导区间 0.031 / 0.033 / 0.035'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object lblT1: TLabel
        Left = 16
        Top = 84
        Width = 1150
        Height = 40
        AutoSize = False
        Caption = '硬活'
        Font.Charset = GB2312_CHARSET
        Font.Color = 4169954
        Font.Height = -13
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
        WordWrap = True
            end
      object lblT2: TLabel
        Left = 16
        Top = 172
        Width = 1150
        Height = 40
        AutoSize = False
        Caption = '日间主力'
        Font.Charset = GB2312_CHARSET
        Font.Color = 4169954
        Font.Height = -13
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
        WordWrap = True
            end
      object lblT3: TLabel
        Left = 16
        Top = 260
        Width = 1150
        Height = 40
        AutoSize = False
        Caption = '夜间批量'
        Font.Charset = GB2312_CHARSET
        Font.Color = 4169954
        Font.Height = -13
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
        WordWrap = True
            end
      object lblT4: TLabel
        Left = 16
        Top = 348
        Width = 1150
        Height = 40
        AutoSize = False
        Caption = '轻活'
        Font.Charset = GB2312_CHARSET
        Font.Color = 4169954
        Font.Height = -13
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
        WordWrap = True
            end
      object sgPlan: TStringGrid
        Left = 16
        Top = 404
        Width = 1180
        Height = 224
        Anchors = [akLeft, akTop, akRight, akBottom]
        Color = 2435633
        ColCount = 3
        DefaultRowHeight = 34
        FixedColor = 2435633
        FixedCols = 0
        RowCount = 5
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        Options = [goVertLine, goHorzLine, goRangeSelect]
        ParentFont = False
        TabOrder = 0
        OnDrawCell = sgTiersDrawCell
      end
    end
  end
end
