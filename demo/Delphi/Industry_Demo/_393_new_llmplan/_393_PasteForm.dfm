object PasteForm: TPasteForm
  Left = 0
  Top = 0
  Caption = '393 价目表 · 提示词 → 粘贴 → 解析'
  ClientHeight = 820
  ClientWidth = 1100
  Color = 1974824
  Constraints.MinHeight = 700
  Constraints.MinWidth = 980
  Font.Charset = GB2312_CHARSET
  Font.Color = 15986150
  Font.Height = -12
  Font.Name = 'Microsoft YaHei UI'
  Font.Style = []
  Position = poScreenCenter
  Scaled = False
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  object pnlHead: TPanel
    Left = 0
    Top = 0
    Width = 1100
    Height = 92
    Align = alTop
    BevelOuter = bvNone
    Color = 1974824
    TabOrder = 0
    object lblTag: TLabel
      Left = 24
      Top = 12
      Width = 300
      Height = 17
      Caption = '第 1 步 → 第 2 步：把大模型的报价变成一张能算钱的表'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object lblTitle: TLabel
      Left = 24
      Top = 34
      Width = 640
      Height = 29
      Caption = '价目表：先问大模型，再把它的回答贴回来'
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -21
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblSub: TLabel
      Left = 24
      Top = 66
      Width = 640
      Height = 17
      Caption = '提示词已备好，整段复制发给任意大模型；它回你一张全球价目表，原样粘回来就能解析'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object btnTab1: TButton
      Left = 760
      Top = 46
      Width = 150
      Height = 32
      Caption = '① 提示词'
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -14
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
      TabOrder = 0
      OnClick = btnTab1Click
    end
    object btnTab2: TButton
      Left = 922
      Top = 46
      Width = 154
      Height = 32
      Caption = '② 粘贴解析'
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -14
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
      TabOrder = 1
      OnClick = btnTab2Click
    end
  end
  object pnlFoot: TPanel
    Left = 0
    Top = 756
    Width = 1100
    Height = 64
    Align = alBottom
    BevelOuter = bvNone
    Color = 2435633
    TabOrder = 1
    object lblFootText: TLabel
      Left = 24
      Top = 22
      Width = 620
      Height = 17
      Caption = '解析出来的价目只用于本次计算，不联网、不写注册表'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
    end
    object btnCancel: TButton
      Left = 792
      Top = 16
      Width = 120
      Height = 34
      Anchors = [akTop, akRight]
      Caption = '取消'
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -14
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = []
      ParentFont = False
      TabOrder = 0
      OnClick = btnCancelClick
    end
    object btnApply: TButton
      Left = 924
      Top = 16
      Width = 152
      Height = 34
      Anchors = [akTop, akRight]
      Caption = '用这份价表算方案'
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -14
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
      TabOrder = 1
      OnClick = btnApplyClick
    end
  end
  object pnlBody: TPanel
    Left = 0
    Top = 92
    Width = 1100
    Height = 664
    Align = alClient
    BevelOuter = bvNone
    Color = 1974824
    TabOrder = 2
    object pnlStep1: TPanel
      Left = 0
      Top = 0
      Width = 1100
      Height = 664
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      TabOrder = 0
      object memoPrompt: TMemo
        Left = 16
        Top = 12
        Width = 1068
        Height = 540
        Anchors = [akLeft, akTop, akRight]
        BorderStyle = bsNone
        Color = 2435633
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -13
        Font.Name = 'Consolas'
        Font.Style = []
        Lines.Strings = (
          '(prompt)')
        ParentFont = False
        ReadOnly = True
        ScrollBars = ssVertical
        TabOrder = 0
      end
      object pnlCopy: TPanel
        Left = 16
        Top = 564
        Width = 1068
        Height = 56
        Anchors = [akLeft, akTop, akRight]
        BevelOuter = bvNone
        Color = 1974824
        TabOrder = 1
        object btnCopy: TButton
          Left = 0
          Top = 8
          Width = 208
          Height = 36
          Caption = '复制这段提示词'
          Font.Charset = GB2312_CHARSET
          Font.Color = 15986150
          Font.Height = -14
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = [fsBold]
          ParentFont = False
          TabOrder = 0
          OnClick = btnCopyClick
        end
        object lblCopyHint: TLabel
          Left = 224
          Top = 18
          Width = 820
          Height = 17
          Caption = '复制后发给任意大模型（豆包 / ChatGPT / Claude 都行），再切到「② 粘贴解析」'
          Font.Charset = GB2312_CHARSET
          Font.Color = 10852491
          Font.Height = -12
          Font.Name = 'Microsoft YaHei UI'
          Font.Style = []
          ParentFont = False
        end
      end
    end
    object pnlStep2: TPanel
      Left = 0
      Top = 0
      Width = 1100
      Height = 664
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      TabOrder = 1
      Visible = False
      object lblPasteCap: TLabel
        Left = 16
        Top = 10
        Width = 800
        Height = 17
        Caption = '把大模型的整段回答粘到这里（表格 / 项目符号 / 一段话都认，美元按 7.2 折算）'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object memoPaste: TMemo
        Left = 16
        Top = 36
        Width = 1068
        Height = 200
        Anchors = [akLeft, akTop, akRight]
        BorderStyle = bsNone
        Color = 2435633
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -13
        Font.Name = 'Consolas'
        Font.Style = []
        Lines.Strings = (
          '(paste here)')
        ParentFont = False
        ScrollBars = ssVertical
        TabOrder = 0
      end
      object btnLoadSample: TButton
        Left = 16
        Top = 246
        Width = 184
        Height = 32
        Caption = '载入全球示例价表'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -13
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
        TabOrder = 1
        OnClick = btnLoadSampleClick
      end
      object btnParse: TButton
        Left = 212
        Top = 246
        Width = 124
        Height = 32
        Caption = '解析价表'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -13
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
        TabOrder = 2
        OnClick = btnParseClick
      end
      object lblStat: TLabel
        Left = 352
        Top = 254
        Width = 730
        Height = 17
        Anchors = [akLeft, akTop, akRight]
        Caption = '等粘贴'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        ParentFont = False
      end
      object sgParsed: TStringGrid
        Left = 16
        Top = 286
        Width = 1068
        Height = 360
        Anchors = [akLeft, akTop, akRight, akBottom]
        Color = 1974824
        ColCount = 8
        DefaultRowHeight = 22
        FixedColor = 2435633
        FixedCols = 0
        RowCount = 2
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = []
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goRangeSelect]
        ParentFont = False
        TabOrder = 3
        OnDrawCell = sgParsedDrawCell
      end
    end
  end
end
