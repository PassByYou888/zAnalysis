object RetForm: TRetForm
  Left = 0
  Top = 0
  Caption = '406 退货核算与损耗归因'
  ClientHeight = 900
  ClientWidth = 1360
  Color = 1974824
  Constraints.MinHeight = 860
  Constraints.MinWidth = 1360
  DoubleBuffered = True
  Font.Charset = GB2312_CHARSET
  Font.Color = 15986150
  Font.Height = -13
  Font.Name = 'Microsoft YaHei UI'
  Font.Style = []
  Position = poScreenCenter
  OnCreate = FormCreate
  TextHeight = 17
  object pnlHead: TPanel
    Left = 0
    Top = 0
    Width = 1360
    Height = 92
    Align = alTop
    BevelOuter = bvNone
    Color = 1974824
    ParentBackground = False
    ParentColor = False
    TabOrder = 0
    object lblTitle: TLabel
      Left = 22
      Top = 12
      Width = 700
      Height = 30
      Caption = '退货烧掉多少毛利 · 三种看法，先修哪一头'
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -21
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblSub: TLabel
      Left = 24
      Top = 50
      Width = 720
      Height = 17
      Caption = '8 个单品 · 按主因 / 按金额 / 按可动作 三种看法互证'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
    object lblPage: TLabel
      Left = 1150
      Top = 16
      Width = 188
      Height = 22
      Alignment = taRightJustify
      Caption = 'PAGE 1 / 5'
      Font.Charset = GB2312_CHARSET
      Font.Color = 12964175
      Font.Height = -17
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
  end
  object pnlRight: TPanel
    Left = 900
    Top = 92
    Width = 460
    Height = 808
    Align = alRight
    BevelOuter = bvNone
    Color = 1974824
    ParentBackground = False
    ParentColor = False
    TabOrder = 1
    object pnlNav1: TPanel
      Left = 12
      Top = 10
      Width = 212
      Height = 36
      Color = 2435633
      ParentBackground = False
      TabOrder = 0
      OnClick = DoNavClick
      object lblNav1: TLabel
        Left = 12
        Top = 8
        Width = 180
        Height = 19
        Caption = '总览 · 损失排行'
        Font.Charset = GB2312_CHARSET
        Font.Color = 12964175
        Font.Height = -14
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
        Transparent = True
        OnClick = DoNavClick
      end
    end
    object pnlNav2: TPanel
      Tag = 1
      Left = 234
      Top = 10
      Width = 212
      Height = 36
      Color = 2435633
      ParentBackground = False
      TabOrder = 1
      OnClick = DoNavClick
      object lblNav2: TLabel
        Tag = 1
        Left = 12
        Top = 8
        Width = 180
        Height = 19
        Caption = '按主因归因'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -14
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
        Transparent = True
        OnClick = DoNavClick
      end
    end
    object pnlNav3: TPanel
      Tag = 2
      Left = 12
      Top = 52
      Width = 212
      Height = 36
      Color = 2435633
      ParentBackground = False
      TabOrder = 2
      OnClick = DoNavClick
      object lblNav3: TLabel
        Tag = 2
        Left = 12
        Top = 8
        Width = 180
        Height = 19
        Caption = '按金额排'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -14
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
        Transparent = True
        OnClick = DoNavClick
      end
    end
    object pnlNav4: TPanel
      Tag = 3
      Left = 234
      Top = 52
      Width = 212
      Height = 36
      Color = 2435633
      ParentBackground = False
      TabOrder = 3
      OnClick = DoNavClick
      object lblNav4: TLabel
        Tag = 3
        Left = 12
        Top = 8
        Width = 180
        Height = 19
        Caption = '按可动作'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -14
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
        Transparent = True
        OnClick = DoNavClick
      end
    end
    object pnlNav5: TPanel
      Tag = 4
      Left = 12
      Top = 94
      Width = 212
      Height = 36
      Color = 2435633
      ParentBackground = False
      TabOrder = 4
      OnClick = DoNavClick
      object lblNav5: TLabel
        Tag = 4
        Left = 12
        Top = 8
        Width = 180
        Height = 19
        Caption = '闭环 · 工单与台账'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -14
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
        Transparent = True
        OnClick = DoNavClick
      end
    end
    object lblList: TLabel
      Left = 12
      Top = 142
      Width = 300
      Height = 17
      Caption = '明细（滚动查看全部单品）'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
    object lstDetail: TListBox
      Left = 12
      Top = 162
      Width = 434
      Height = 190
      Anchors = [akLeft, akTop, akRight]
      Color = 2435633
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
      TabOrder = 5
      OnClick = DoDetailClick
    end
    object lblWhy: TLabel
      Left = 12
      Top = 362
      Width = 260
      Height = 17
      Caption = '口径与结论'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
    object memWhy: TMemo
      Left = 12
      Top = 382
      Width = 434
      Height = 294
      Anchors = [akLeft, akTop, akRight, akBottom]
      Color = 2435633
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
      ReadOnly = True
      ScrollBars = ssVertical
      TabOrder = 6
    end
    object btnCsv: TButton
      Left = 12
      Top = 690
      Width = 208
      Height = 32
      Anchors = [akLeft, akBottom]
      Caption = '导出读数（CSV）'
      TabOrder = 7
      OnClick = DoCsvClick
    end
    object btnLedger: TButton
      Left = 238
      Top = 690
      Width = 208
      Height = 32
      Anchors = [akLeft, akBottom]
      Caption = '写入台账'
      TabOrder = 8
      OnClick = DoLedgerClick
    end
    object lblFoot: TLabel
      Left = 12
      Top = 732
      Width = 430
      Height = 17
      Anchors = [akLeft, akBottom]
      Caption = '损失 = 退货件数 × 成本单价；数据为退货台账'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -11
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
  end
  object pnlMain: TPanel
    Left = 0
    Top = 92
    Width = 900
    Height = 808
    Align = alClient
    BevelOuter = bvNone
    Color = 1974824
    ParentBackground = False
    ParentColor = False
    TabOrder = 2
    object pg1: TPanel
      Left = 0
      Top = 0
      Width = 900
      Height = 808
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      ParentBackground = False
      TabOrder = 0
      object pnlKpi: TGridPanel
        Left = 0
        Top = 4
        Width = 900
        Height = 92
        Align = alTop
        BevelOuter = bvNone
        Color = 1974824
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
        ParentBackground = False
        ParentColor = False
        RowCollection = <
          item
            Value = 100.000000000000000000
          end>
        TabOrder = 0
        object pnlK1: TPanel
          AlignWithMargins = True
          Left = 3
          Top = 3
          Width = 219
          Height = 86
          Margins.Left = 3
          Margins.Top = 3
          Margins.Right = 3
          Margins.Bottom = 3
          Align = alClient
          BevelOuter = bvNone
          Color = 2435633
          ParentBackground = False
          TabOrder = 0
          object lblK1V: TLabel
            Left = 12
            Top = 8
            Width = 150
            Height = 34
            Caption = '8'
            Font.Charset = GB2312_CHARSET
            Font.Color = 15986150
            Font.Height = -26
            Font.Name = 'Microsoft YaHei UI'
            Font.Style = [fsBold]
            ParentFont = False
            Transparent = True
          end
          object lblK1C: TLabel
            Left = 12
            Top = 50
            Width = 180
            Height = 34
            Anchors = [akLeft, akTop, akRight]
            AutoSize = False
            WordWrap = True
            Caption = '退货单品数'
            Font.Charset = GB2312_CHARSET
            Font.Color = 10852491
            Font.Height = -11
            Font.Name = 'Microsoft YaHei UI'
            ParentFont = False
            Transparent = True
          end
        end
        object pnlK2: TPanel
          AlignWithMargins = True
          Left = 228
          Top = 3
          Width = 219
          Height = 86
          Margins.Left = 3
          Margins.Top = 3
          Margins.Right = 3
          Margins.Bottom = 3
          Align = alClient
          BevelOuter = bvNone
          Color = 2435633
          ParentBackground = False
          TabOrder = 1
          object lblK2V: TLabel
            Left = 12
            Top = 8
            Width = 150
            Height = 34
            Caption = '4'
            Font.Charset = GB2312_CHARSET
            Font.Color = 15986150
            Font.Height = -26
            Font.Name = 'Microsoft YaHei UI'
            Font.Style = [fsBold]
            ParentFont = False
            Transparent = True
          end
          object lblK2C: TLabel
            Left = 12
            Top = 50
            Width = 180
            Height = 34
            Anchors = [akLeft, akTop, akRight]
            AutoSize = False
            WordWrap = True
            Caption = '已开修单'
            Font.Charset = GB2312_CHARSET
            Font.Color = 10852491
            Font.Height = -11
            Font.Name = 'Microsoft YaHei UI'
            ParentFont = False
            Transparent = True
          end
        end
        object pnlK3: TPanel
          AlignWithMargins = True
          Left = 453
          Top = 3
          Width = 219
          Height = 86
          Margins.Left = 3
          Margins.Top = 3
          Margins.Right = 3
          Margins.Bottom = 3
          Align = alClient
          BevelOuter = bvNone
          Color = 2435633
          ParentBackground = False
          TabOrder = 2
          object lblK3V: TLabel
            Left = 12
            Top = 8
            Width = 190
            Height = 34
            Caption = '56,941'
            Font.Charset = GB2312_CHARSET
            Font.Color = 15986150
            Font.Height = -26
            Font.Name = 'Microsoft YaHei UI'
            Font.Style = [fsBold]
            ParentFont = False
            Transparent = True
          end
          object lblK3C: TLabel
            Left = 12
            Top = 50
            Width = 180
            Height = 34
            Anchors = [akLeft, akTop, akRight]
            AutoSize = False
            WordWrap = True
            Caption = '毛利损失合计（元）'
            Font.Charset = GB2312_CHARSET
            Font.Color = 10852491
            Font.Height = -11
            Font.Name = 'Microsoft YaHei UI'
            ParentFont = False
            Transparent = True
          end
        end
        object pnlK4: TPanel
          AlignWithMargins = True
          Left = 678
          Top = 3
          Width = 219
          Height = 86
          Margins.Left = 3
          Margins.Top = 3
          Margins.Right = 3
          Margins.Bottom = 3
          Align = alClient
          BevelOuter = bvNone
          Color = 2435633
          ParentBackground = False
          TabOrder = 3
          object lblK4V: TLabel
            Left = 12
            Top = 8
            Width = 195
            Height = 34
            Caption = '跑步鞋'
            Font.Charset = GB2312_CHARSET
            Font.Color = 15986150
            Font.Height = -20
            Font.Name = 'Microsoft YaHei UI'
            Font.Style = [fsBold]
            ParentFont = False
            Transparent = True
          end
          object lblK4C: TLabel
            Left = 12
            Top = 50
            Width = 180
            Height = 34
            Anchors = [akLeft, akTop, akRight]
            AutoSize = False
            WordWrap = True
            Caption = '单笔最大损失'
            Font.Charset = GB2312_CHARSET
            Font.Color = 10852491
            Font.Height = -11
            Font.Name = 'Microsoft YaHei UI'
            ParentFont = False
            Transparent = True
          end
        end
      end
      object lblCap: TLabel
        Left = 0
        Top = 110
        Width = 500
        Height = 18
        Caption = '按毛利损失排序 · 先修哪一件'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -14
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object sgMain: TStringGrid
        Left = 0
        Top = 134
        Width = 900
        Height = 400
        Anchors = [akLeft, akTop, akRight, akBottom]
        ColCount = 6
        Color = 2435633
        DefaultRowHeight = 30
        FixedColor = 2236164
        FixedCols = 0
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine]
        RowCount = 9
        TabOrder = 1
        OnDrawCell = DrawMain
      end
      object pnlWin: TPanel
        Left = 0
        Top = 542
        Width = 900
        Height = 254
        Anchors = [akLeft, akTop, akRight, akBottom]
        BevelOuter = bvNone
        Color = 2435633
        ParentBackground = False
        TabOrder = 2
        object lblWin1: TLabel
          Left = 16
          Top = 14
          Width = 420
          Height = 17
          Caption = '三种看法各自点名的件数'
          Font.Charset = GB2312_CHARSET
          Font.Color = 10852491
          Font.Height = -12
          Font.Name = 'Microsoft YaHei UI'
          ParentFont = False
          Transparent = True
        end
        object lblWin2: TLabel
          Left = 16
          Top = 44
          Width = 860
          Height = 22
          Caption = '主因归因 3 类 · 金额前四 4 件 · 可动作 4 件'
          Font.Charset = GB2312_CHARSET
          Font.Color = 12964175
          Font.Height = -16
          Font.Name = 'Microsoft YaHei UI'
          ParentFont = False
          Transparent = True
        end
        object lblWin3: TLabel
          Left = 16
          Top = 74
          Width = 860
          Height = 17
          Caption = '四件已开修单，占损失的 68%'
          Font.Charset = GB2312_CHARSET
          Font.Color = 10852491
          Font.Height = -12
          Font.Name = 'Microsoft YaHei UI'
          ParentFont = False
          Transparent = True
        end
        object lblNote: TLabel
          Left = 16
          Top = 102
          Width = 860
          Height = 90
          AutoSize = False
          WordWrap = True
          Caption = '归因按主因归类，未填原因的单独成一类；可动作只看有没有具体修法'
          Font.Charset = GB2312_CHARSET
          Font.Color = 8420960
          Font.Height = -11
          Font.Name = 'Microsoft YaHei UI'
          ParentFont = False
          Transparent = True
        end
      end
    end
    object pgCause: TPanel
      Left = 0
      Top = 0
      Width = 900
      Height = 808
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      ParentBackground = False
      TabOrder = 1
      Visible = False
      object lblCauseCap: TLabel
        Left = 0
        Top = 6
        Width = 860
        Height = 18
        Caption = '主因归因 · 三类原因各吃掉多少毛利'
        Font.charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -14
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object lblCauseSub: TLabel
        Left = 0
        Top = 30
        Width = 860
        Height = 17
        Caption = '描述不符 / 质量问题 / 未填原因'
        Font.charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
      end
      object sgCause: TStringGrid
        Left = 0
        Top = 54
        Width = 900
        Height = 240
        Anchors = [akLeft, akTop, akRight]
        ColCount = 4
        Color = 2435633
        DefaultRowHeight = 34
        FixedColor = 2236164
        FixedCols = 0
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine]
        RowCount = 4
        TabOrder = 0
        OnDrawCell = DrawMain
      end
      object pbCause: TPaintBox
        Left = 0
        Top = 306
        Width = 900
        Height = 500
        Anchors = [akLeft, akTop, akRight, akBottom]
        OnPaint = PaintCause
      end
    end
    object pgItem: TPanel
      Left = 0
      Top = 0
      Width = 900
      Height = 808
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      ParentBackground = False
      TabOrder = 2
      Visible = False
      object lblItemCap: TLabel
        Left = 0
        Top = 6
        Width = 860
        Height = 18
        Caption = '按金额排 · 一件一件算清楚'
        Font.charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -14
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object lblItemSub: TLabel
        Left = 0
        Top = 30
        Width = 860
        Height = 17
        Caption = '退货件数 × 成本单价 = 毛利损失'
        Font.charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
      end
      object sgItem: TStringGrid
        Left = 0
        Top = 54
        Width = 900
        Height = 744
        Anchors = [akLeft, akTop, akRight, akBottom]
        ColCount = 6
        Color = 2435633
        DefaultRowHeight = 40
        FixedColor = 2236164
        FixedCols = 0
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine]
        RowCount = 9
        TabOrder = 0
        OnDrawCell = DrawMain
      end
    end
    object pgAction: TPanel
      Left = 0
      Top = 0
      Width = 900
      Height = 808
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      ParentBackground = False
      TabOrder = 3
      Visible = False
      object lblActCap: TLabel
        Left = 0
        Top = 6
        Width = 860
        Height = 18
        Caption = '可动作 · 有具体修法的先做'
        Font.charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -14
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object lblActSub: TLabel
        Left = 0
        Top = 30
        Width = 860
        Height = 17
        Caption = '未填原因的先补原因，才有修法'
        Font.charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
      end
      object sgAction: TStringGrid
        Left = 0
        Top = 54
        Width = 900
        Height = 744
        Anchors = [akLeft, akTop, akRight, akBottom]
        ColCount = 5
        Color = 2435633
        DefaultRowHeight = 40
        FixedColor = 2236164
        FixedCols = 0
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine]
        RowCount = 5
        TabOrder = 0
        OnDrawCell = DrawMain
      end
    end
    object pgLedger: TPanel
      Left = 0
      Top = 0
      Width = 900
      Height = 808
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      ParentBackground = False
      TabOrder = 4
      Visible = False
      object lblLedCap: TLabel
        Left = 0
        Top = 6
        Width = 860
        Height = 18
        Caption = '闭环 · 修单进台账，损失留档'
        Font.charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -14
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object sgLedger: TStringGrid
        Left = 0
        Top = 34
        Width = 900
        Height = 300
        Anchors = [akLeft, akTop, akRight]
        ColCount = 4
        Color = 2435633
        DefaultRowHeight = 30
        FixedColor = 2236164
        FixedCols = 0
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine]
        RowCount = 3
        TabOrder = 0
        OnDrawCell = DrawMain
      end
      object memNote: TMemo
        Left = 0
        Top = 344
        Width = 900
        Height = 460
        Anchors = [akLeft, akTop, akRight, akBottom]
        Color = 2435633
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -13
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
        ReadOnly = True
        ScrollBars = ssVertical
        TabOrder = 1
      end
    end
  end
end
