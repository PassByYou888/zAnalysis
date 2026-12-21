object MoldForm: TMoldForm
  Left = 0
  Top = 0
  Caption = '410 注塑换模排序与机台产能'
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
      Width = 720
      Height = 30
      Caption = '同一批订单 · 换个顺序，少换几趟模'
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
      Width = 740
      Height = 17
      Caption = '1 台注塑机 · 8 张工单 · 3 种排法：交期优先 / 材质颜色分组 / 分组内按交期'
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
        Caption = '总览 · 谁最该先动'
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
        Caption = 'R1 · 交期优先'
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
        Caption = 'R2 · 材质颜色分组'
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
        Caption = 'R3 · 分组内按交期'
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
        Caption = '闭环 · 换模台账'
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
      Caption = '明细（滚动查看全部工单）'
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
      Height = 186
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
      Top = 358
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
      Top = 378
      Width = 434
      Height = 298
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
      Caption = '换模：同料同色 0.4h · 同料异色 0.9h · 异料 1.8h · 首件冷机 1.5h · 机时 180 元/时'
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
            Caption = '待产订单'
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
            Caption = '6'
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
            Caption = '交期告急'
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
            Caption = '19,728'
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
            Caption = '机台成本合计（元）'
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
            Caption = '齿轮'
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
            Caption = '最吃产能'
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
        Width = 600
        Height = 18
        Caption = '按机台成本排序 · 谁最吃产能'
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
        Height = 456
        Anchors = [akLeft, akTop, akRight, akBottom]
        ColCount = 7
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
        Top = 598
        Width = 900
        Height = 198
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
          Caption = '三口径的实际结果'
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
          Caption = 'R1 2,059 秒 · R2 2,059 秒 · R3 2,562 秒'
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
          Caption = '波次合并多走 503 秒，但少跑 3 趟'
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
          Caption = '效率口径：累计完工小时 ÷ 交期折算小时，逾期即算延误'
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
      Height = 808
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
        Caption = 'R1 · 交期优先：按距离最短走'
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
        Caption = '每张工单的材质、批量与累计完工'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
      end
      object sgRoute: TStringGrid
        Left = 0
        Top = 54
        Width = 900
        Height = 380
        Anchors = [akLeft, akTop, akRight]
        ColCount = 5
        Color = 2435633
        DefaultRowHeight = 30
        FixedColor = 2236164
        FixedCols = 0
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine]
        RowCount = 9
        TabOrder = 0
        OnDrawCell = DrawRoute
      end
      object pbRoute: TPaintBox
        Left = 0
        Top = 446
        Width = 900
        Height = 320
        Anchors = [akLeft, akTop, akRight]
        OnPaint = PaintRoute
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
      TabOrder = 2
      Visible = False
      object lblLedCap: TLabel
        Left = 0
        Top = 6
        Width = 860
        Height = 18
        Caption = '闭环 · 换模工时进台账，机台成本留档'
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
        DefaultRowHeight = 30
        FixedColor = 2236164
        FixedCols = 0
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine]
        RowCount = 4
        TabOrder = 0
        OnDrawCell = DrawRoute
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
