object ShiftForm: TShiftForm
  Left = 0
  Top = 0
  Caption = '404 门店排班与加班成本'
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
  OnResize = FormResize
  TextHeight = 17
  object pnlHead: TPanel
    Left = 0
    Top = 0
    Width = 1360
    Height = 88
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
      Caption = '门店该排几个人 · 三个班次口径，差在周末顶不顶得住'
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
      Caption = '7 天 × 3 班 · 客流折算需求人数，在岗与需求的差就是缺口'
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
    Top = 88
    Width = 460
    Height = 812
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
      Height = 38
      Color = 2435633
      ParentBackground = False
      TabOrder = 0
      OnClick = DoNavClick
      object lblNav1: TLabel
        Left = 12
        Top = 9
        Width = 180
        Height = 19
        Caption = '总览 · 全周排班'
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
      Height = 38
      Color = 2435633
      ParentBackground = False
      TabOrder = 1
      OnClick = DoNavClick
      object lblNav2: TLabel
        Tag = 1
        Left = 12
        Top = 9
        Width = 180
        Height = 19
        Caption = 'R1 · 客流除以 100'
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
      Top = 54
      Width = 212
      Height = 38
      Color = 2435633
      ParentBackground = False
      TabOrder = 2
      OnClick = DoNavClick
      object lblNav3: TLabel
        Tag = 2
        Left = 12
        Top = 9
        Width = 180
        Height = 19
        Caption = 'R2 · 周末加码'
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
      Top = 54
      Width = 212
      Height = 38
      Color = 2435633
      ParentBackground = False
      TabOrder = 3
      OnClick = DoNavClick
      object lblNav4: TLabel
        Tag = 3
        Left = 12
        Top = 9
        Width = 180
        Height = 19
        Caption = 'R3 · 实排对齐'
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
      Top = 98
      Width = 212
      Height = 38
      Color = 2435633
      ParentBackground = False
      TabOrder = 4
      OnClick = DoNavClick
      object lblNav5: TLabel
        Tag = 4
        Left = 12
        Top = 9
        Width = 180
        Height = 19
        Caption = '闭环 · 调班与台账'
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
      Top = 148
      Width = 260
      Height = 17
      Caption = '明细（滚动查看全部班次）'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
    object lstDetail: TListBox
      Left = 12
      Top = 168
      Width = 434
      Height = 196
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
      Top = 372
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
      Top = 392
      Width = 434
      Height = 294
      Anchors = [akLeft, akTop, akRight, akBottom]
      Color = 2435633
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
      ReadOnly = True
      ScrollBars = ssVertical
      TabOrder = 6
    end
    object btnCsv: TButton
      Left = 12
      Top = 700
      Width = 208
      Height = 34
      Anchors = [akLeft, akBottom]
      Caption = '导出排班（CSV）'
      TabOrder = 7
      OnClick = DoCsvClick
    end
    object btnLedger: TButton
      Left = 238
      Top = 700
      Width = 208
      Height = 34
      Anchors = [akLeft, akBottom]
      Caption = '写入台账'
      TabOrder = 8
      OnClick = DoLedgerClick
    end
    object lblFoot: TLabel
      Left = 12
      Top = 744
      Width = 430
      Height = 17
      Anchors = [akLeft, akBottom]
      Caption = '第 1 / 5 页 · 工时 = 在岗人数 × 8 小时，时价 42 元'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -11
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
  end
  object pnlMain: TPanel
    Left = 0
    Top = 88
    Width = 900
    Height = 812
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
      Height = 812
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      ParentBackground = False
      TabOrder = 0
      object pnlKpi: TGridPanel
        Left = 0
        Top = 6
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
            Caption = '21'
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
            Caption = '班次（7 天 × 3 班）'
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
            Caption = '2'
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
            Caption = '需要调班的班次'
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
            Caption = '17,472'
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
            Caption = '全周人工成本（元）'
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
            Width = 190
            Height = 34
            Caption = '周六'
            Font.Charset = GB2312_CHARSET
            Font.Color = 15986150
            Font.Height = -22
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
            Caption = '缺口最集中的一天'
            Font.Charset = GB2312_CHARSET
            Font.Color = 10852491
            Font.Height = -11
            Font.Name = 'Microsoft YaHei UI'
            ParentFont = False
            Transparent = True
          end
        end
      end
      object lblGridCap: TLabel
        Left = 0
        Top = 106
        Width = 500
        Height = 18
        Caption = '全周 21 个班次 · 客流、需求、在岗、缺口'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -14
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object sgSlots: TStringGrid
        Left = 0
        Top = 130
        Width = 900
        Height = 470
        Anchors = [akLeft, akTop, akRight, akBottom]
        ColCount = 8
        Color = 2435633
        DefaultRowHeight = 20
        FixedColor = 2236164
        FixedCols = 0
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine]
        RowCount = 22
        TabOrder = 1
        OnDrawCell = DrawSlots
      end
      object pnlWin: TPanel
        Left = 0
        Top = 610
        Width = 900
        Height = 196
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
          Caption = '三路口径谁更贴实际'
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
          Caption = 'R1 客流除 100 · 缺口 0 人'
          Font.Charset = GB2312_CHARSET
          Font.Color = 12964175
          Font.Height = -16
          Font.Name = 'Microsoft YaHei UI'
          ParentFont = False
          Transparent = True
        end
        object lblWin3: TLabel
          Left = 16
          Top = 72
          Width = 860
          Height = 17
          Caption = '在岗合计 52 人次 · 工时 416 小时 · 时价 42 元'
          Font.Charset = GB2312_CHARSET
          Font.Color = 10852491
          Font.Height = -12
          Font.Name = 'Microsoft YaHei UI'
          ParentFont = False
          Transparent = True
        end
        object lblNote: TLabel
          Left = 16
          Top = 100
          Width = 860
          Height = 80
          AutoSize = False
          WordWrap = True
          Caption = '需求人数按客流折算；加班只发生在需求超过在岗且无法调班的班次；调班来源是同日其他班的富余人力'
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
      Height = 812
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      ParentBackground = False
      TabOrder = 1
      Visible = False
      object lblRouteCap: TLabel
        Left = 0
        Top = 8
        Width = 860
        Height = 18
        Caption = 'R1 · 客流除以 100，向上取整'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -14
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object lblRouteSub: TLabel
        Left = 0
        Top = 32
        Width = 860
        Height = 17
        Caption = '逐班看需求与在岗'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -11
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
      end
      object sgRoute: TStringGrid
        Left = 0
        Top = 56
        Width = 900
        Height = 430
        Anchors = [akLeft, akTop, akRight]
        ColCount = 6
        Color = 2435633
        DefaultRowHeight = 20
        FixedColor = 2236164
        FixedCols = 0
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine]
        RowCount = 22
        TabOrder = 0
        OnDrawCell = DrawRoute
      end
      object pbTraffic: TPaintBox
        Left = 0
        Top = 492
        Width = 900
        Height = 314
        Anchors = [akLeft, akTop, akRight, akBottom]
        OnPaint = PaintTraffic
      end
    end
    object pgLedger: TPanel
      Left = 0
      Top = 0
      Width = 900
      Height = 812
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      ParentBackground = False
      TabOrder = 2
      Visible = False
      object lblLedCap: TLabel
        Left = 0
        Top = 8
        Width = 860
        Height = 18
        Caption = '闭环 · 调班单进台账，加班费留档'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -14
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object sgLedger: TStringGrid
        Left = 0
        Top = 36
        Width = 900
        Height = 300
        Anchors = [akLeft, akTop, akRight]
        ColCount = 5
        Color = 2435633
        DefaultRowHeight = 26
        FixedColor = 2236164
        FixedCols = 0
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine]
        RowCount = 2
        TabOrder = 0
        OnDrawCell = DrawRoute
      end
      object memNote: TMemo
        Left = 0
        Top = 346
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
