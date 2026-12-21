object ProcForm: TProcForm
  Left = 0
  Top = 0
  Caption = '405 采购比价与总拥有成本'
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
    Height = 96
    Align = alTop
    BevelOuter = bvNone
    Color = 1974824
    ParentBackground = False
    ParentColor = False
    TabOrder = 0
    object lblTitle: TLabel
      Left = 22
      Top = 12
      Width = 660
      Height = 30
      Caption = '采购比价 · 同一个件，三家报价差在哪'
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -21
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblSub: TLabel
      Left = 24
      Top = 46
      Width = 700
      Height = 17
      Caption = '6 种物料 · 18 份报价 · 三口径互证：只看单价会选错人'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
    object lblRoute: TLabel
      Left = 24
      Top = 68
      Width = 700
      Height = 17
      Caption = 'R1 最低单价 / R2 最低总拥有成本 / R3 加权绩效（15% 价格 + 85% 质量交期）'
      Font.Charset = GB2312_CHARSET
      Font.Color = 12964175
      Font.Height = -11
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
    object lblPage: TLabel
      Left = 1150
      Top = 14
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
    Top = 96
    Width = 460
    Height = 804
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
        Caption = '总览 · 谁最该先换'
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
        Caption = 'R1 · 最低单价'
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
        Caption = 'R2 · 总拥有成本'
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
        Caption = 'R3 · 加权绩效'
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
        Caption = '闭环 · 比价单与台账'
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
      Top = 144
      Width = 300
      Height = 17
      Caption = '明细（滚动查看全部物料）'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
    object lstDetail: TListBox
      Left = 12
      Top = 164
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
      Top = 364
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
      Top = 384
      Width = 434
      Height = 292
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
      Top = 692
      Width = 208
      Height = 32
      Anchors = [akLeft, akBottom]
      Caption = '导出读数（CSV）'
      TabOrder = 7
      OnClick = DoCsvClick
    end
    object btnLedger: TButton
      Left = 238
      Top = 692
      Width = 208
      Height = 32
      Anchors = [akLeft, akBottom]
      Caption = '写入台账'
      TabOrder = 8
      OnClick = DoLedgerClick
    end
    object lblFoot: TLabel
      Left = 12
      Top = 734
      Width = 430
      Height = 17
      Anchors = [akLeft, akBottom]
      Caption = 'TCO 已含运费、账期资金占用、不良返工'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -11
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
  end
  object pnlMain: TPanel
    Left = 0
    Top = 96
    Width = 900
    Height = 804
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
      Height = 804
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
            Width = 120
            Height = 34
            Caption = '6'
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
            Caption = '物料项数'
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
            Width = 120
            Height = 34
            Caption = '3'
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
            Caption = '建议换供应商的件数'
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
            Caption = '11,520'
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
            Caption = '年节省合计（元）'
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
            Caption = '三角带 A-1200'
            Font.Charset = GB2312_CHARSET
            Font.Color = 15986150
            Font.Height = -18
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
            Caption = '单笔最大节省'
            Font.Charset = GB2312_CHARSET
            Font.Color = 10852491
            Font.Height = -11
            Font.Name = 'Microsoft YaHei UI'
            ParentFont = False
            Transparent = True
          end
        end
      end
      object lblRankCap: TLabel
        Left = 0
        Top = 112
        Width = 500
        Height = 18
        Caption = '按年节省排序 · 谁最该先换'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -14
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object sgRank: TStringGrid
        Left = 0
        Top = 136
        Width = 900
        Height = 396
        Anchors = [akLeft, akTop, akRight, akBottom]
        ColCount = 4
        Color = 2435633
        DefaultRowHeight = 54
        FixedColor = 2236164
        FixedCols = 0
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine]
        RowCount = 7
        TabOrder = 1
        OnDrawCell = DrawRank
      end
      object pnlWin: TPanel
        Left = 0
        Top = 540
        Width = 900
        Height = 256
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
          Caption = '三路口径的实际胜出次数'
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
          Caption = 'R1 只看单价 2 次   R2 总拥有成本 2 次   R3 加权绩效 2 次'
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
          Caption = '平均每项年节省 1,920 · 合计 11,520'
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
          Height = 80
          AutoSize = False
          WordWrap = True
          Caption = 'TCO 已含运费、账期资金占用、不良返工；数据为现场询价台账'
          Font.Charset = GB2312_CHARSET
          Font.Color = 8420960
          Font.Height = -11
          Font.Name = 'Microsoft YaHei UI'
          ParentFont = False
          Transparent = True
        end
      end
    end
    object pgRoute: TPanel
      Left = 0
      Top = 0
      Width = 900
      Height = 804
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      ParentBackground = False
      TabOrder = 1
      Visible = False
      object lblRouteCap: TLabel
        Left = 0
        Top = 6
        Width = 860
        Height = 18
        Caption = 'R1 · 最低单价：谁报价低选谁'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -14
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object lblRouteSub: TLabel
        Left = 0
        Top = 30
        Width = 860
        Height = 17
        Caption = '三家报价、本路选中、年节省'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
      end
      object sgQuote: TStringGrid
        Left = 0
        Top = 54
        Width = 900
        Height = 380
        Anchors = [akLeft, akTop, akRight]
        ColCount = 7
        Color = 2435633
        DefaultRowHeight = 40
        FixedColor = 2236164
        FixedCols = 0
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine]
        RowCount = 7
        TabOrder = 0
        OnDrawCell = DrawQuote
      end
      object pbQuote: TPaintBox
        Left = 0
        Top = 446
        Width = 900
        Height = 358
        Anchors = [akLeft, akTop, akRight, akBottom]
        OnPaint = PaintQuote
      end
    end
    object pgLedger: TPanel
      Left = 0
      Top = 0
      Width = 900
      Height = 804
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      ParentBackground = False
      TabOrder = 2
      Visible = False
      object lblLedCap: TLabel
        Left = 0
        Top = 6
        Width = 860
        Height = 18
        Caption = '闭环 · 比价单进台账，节省留档'
        Font.Charset = GB2312_CHARSET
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
        Height = 320
        Anchors = [akLeft, akTop, akRight]
        ColCount = 5
        Color = 2435633
        DefaultRowHeight = 28
        FixedColor = 2236164
        FixedCols = 0
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine]
        RowCount = 3
        TabOrder = 0
        OnDrawCell = DrawQuote
      end
      object memNote: TMemo
        Left = 0
        Top = 364
        Width = 900
        Height = 440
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
