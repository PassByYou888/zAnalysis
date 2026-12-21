object MoldForm: TMoldForm
  Left = 0
  Top = 0
  Caption = '377 湿区霉斑 - 用真实照片读出要除霉的面积'
  ClientHeight = 900
  ClientWidth = 1440
  Color = 1974824
  Constraints.MinHeight = 860
  Constraints.MinWidth = 1360
  Font.Charset = GB2312_CHARSET
  Font.Color = 15986150
  Font.Height = -13
  Font.Name = 'Microsoft YaHei UI'
  Font.Style = []
  Position = poScreenCenter
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  OnResize = FormResize
  TextHeight = 17
  object pnlHead: TPanel
    Left = 0
    Top = 0
    Width = 1440
    Height = 96
    Align = alTop
    BevelOuter = bvNone
    Color = 1974824
    ParentBackground = False
    ParentColor = False
    TabOrder = 0
    object lblTitle: TLabel
      Left = 24
      Top = 14
      Width = 700
      Height = 32
      Caption = '湿区霉斑 · 用真实照片读出要除霉的面积'
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -24
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblSub: TLabel
      Left = 26
      Top = 56
      Width = 780
      Height = 17
      Caption = '六张实拍：洁净瓷砖、缝沿霉斑、初期霉点、管根霉斑、空置淋浴间、浴角重霉   输入只有 JPEG'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
    object lblPage: TLabel
      Left = 1236
      Top = 20
      Width = 180
      Height = 22
      Alignment = taRightJustify
      Anchors = [akTop, akRight]
      Caption = 'PAGE 1 / 4'
      Font.Charset = GB2312_CHARSET
      Font.Color = 12964175
      Font.Height = -17
      Font.Name = 'Microsoft YaHei UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
  end
  object pnlRight: TPanel
    Left = 904
    Top = 96
    Width = 536
    Height = 804
    Align = alRight
    BevelOuter = bvNone
    Color = 1974824
    ParentBackground = False
    ParentColor = False
    TabOrder = 1
    object pnlNav1: TPanel
      Left = 16
      Top = 12
      Width = 504
      Height = 40
      Color = 2435633
      ParentBackground = False
      TabOrder = 0
      OnClick = DoNavClick
      object lblNav1: TLabel
        Left = 14
        Top = 10
        Width = 460
        Height = 19
        Caption = '总览 · 六张真图'
        Font.Charset = GB2312_CHARSET
        Font.Color = 12964175
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
        Transparent = True
        OnClick = DoNavClick
      end
    end
    object pnlNav2: TPanel
      Tag = 1
      Left = 16
      Top = 58
      Width = 504
      Height = 40
      Color = 2435633
      ParentBackground = False
      TabOrder = 1
      OnClick = DoNavClick
      object lblNav2: TLabel
        Tag = 1
        Left = 14
        Top = 10
        Width = 460
        Height = 19
        Caption = 'R1 暗斑阈值'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
        Transparent = True
        OnClick = DoNavClick
      end
    end
    object pnlNav3: TPanel
      Tag = 2
      Left = 16
      Top = 104
      Width = 504
      Height = 40
      Color = 2435633
      ParentBackground = False
      TabOrder = 2
      OnClick = DoNavClick
      object lblNav3: TLabel
        Tag = 2
        Left = 14
        Top = 10
        Width = 460
        Height = 19
        Caption = 'R2 逐带 Otsu'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
        Transparent = True
        OnClick = DoNavClick
      end
    end
    object pnlNav4: TPanel
      Tag = 3
      Left = 16
      Top = 150
      Width = 504
      Height = 40
      Color = 2435633
      ParentBackground = False
      TabOrder = 3
      OnClick = DoNavClick
      object lblNav4: TLabel
        Tag = 3
        Left = 14
        Top = 10
        Width = 460
        Height = 19
        Caption = '闭环 · 工单与台账'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -15
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
        Transparent = True
        OnClick = DoNavClick
      end
    end
    object lblAux: TLabel
      Left = 16
      Top = 204
      Width = 200
      Height = 17
      Caption = '辅助图表'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
    object cboAux: TComboBox
      Left = 16
      Top = 224
      Width = 300
      Height = 25
      Style = csDropDownList
      TabOrder = 4
      OnChange = DoAuxChange
    end
    object chkMark: TCheckBox
      Left = 330
      Top = 226
      Width = 180
      Height = 21
      Caption = '标出判缺的段'
      Checked = True
      State = cbChecked
      TabOrder = 5
      OnClick = DoMarkChange
    end
    object lblList: TLabel
      Left = 16
      Top = 262
      Width = 300
      Height = 17
      Caption = '判得最缺的带 / 路线成绩（可滚动）'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
    object lstBand: TListBox
      Left = 16
      Top = 282
      Width = 504
      Height = 210
      Anchors = [akLeft, akTop, akRight]
      Color = 2435633
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
      TabOrder = 6
      OnClick = DoListClick
    end
    object lblWhy: TLabel
      Left = 16
      Top = 502
      Width = 300
      Height = 17
      Caption = '这条路线读错了什么'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
    object memWhy: TMemo
      Left = 16
      Top = 522
      Width = 504
      Height = 196
      Anchors = [akLeft, akTop, akRight, akBottom]
      Color = 2435633
      Font.Charset = GB2312_CHARSET
      Font.Color = 15986150
      Font.Height = -13
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
      ReadOnly = True
      ScrollBars = ssVertical
      TabOrder = 7
    end
    object btnCsv: TButton
      Left = 16
      Top = 728
      Width = 244
      Height = 34
      Anchors = [akLeft, akBottom]
      Caption = '导出读数（CSV）'
      TabOrder = 8
      OnClick = DoCsvClick
    end
    object btnLedger: TButton
      Left = 276
      Top = 728
      Width = 244
      Height = 34
      Anchors = [akLeft, akBottom]
      Caption = '写入巡检台账'
      TabOrder = 9
      OnClick = DoLedgerClick
    end
    object lblFoot: TLabel
      Left = 16
      Top = 772
      Width = 480
      Height = 17
      Anchors = [akLeft, akBottom]
      Caption = 'page 1 / 4 · 真控件 + GDI 绘图 · 读数是本机复算'
      Font.Charset = GB2312_CHARSET
      Font.Color = 10852491
      Font.Height = -12
      Font.Name = 'Microsoft YaHei UI'
      ParentFont = False
    end
  end
  object pnlMain: TPanel
    Left = 0
    Top = 96
    Width = 904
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
      Width = 904
      Height = 804
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      ParentBackground = False
      ParentColor = False
      TabOrder = 0
      object pnlKpi: TGridPanel
        Left = 0
        Top = 6
        Width = 904
        Height = 90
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
          Width = 220
          Height = 84
          Margins.Left = 3
          Margins.Top = 3
          Margins.Right = 3
          Margins.Bottom = 3
          Align = alClient
          BevelOuter = bvNone
          Color = 2435633
          ParentBackground = False
          ParentColor = False
          TabOrder = 0
          object lblK1V: TLabel
            Left = 14
            Top = 8
            Width = 60
            Height = 32
            Caption = '6 张'
            Font.Charset = GB2312_CHARSET
            Font.Color = 15986150
            Font.Height = -24
            Font.Name = 'Microsoft YaHei UI'
            Font.Style = [fsBold]
            ParentFont = False
            Transparent = True
          end
          object lblK1C: TLabel
            Left = 14
            Top = 44
            Width = 180
            Height = 34
            Anchors = [akLeft, akTop, akRight]
            AutoSize = False
            WordWrap = True
            Caption = '实拍 JPEG，不是合成图'
            Font.Charset = GB2312_CHARSET
            Font.Color = 10852491
            Font.Height = -12
            Font.Name = 'Microsoft YaHei UI'
            ParentFont = False
            Transparent = True
          end
        end
        object pnlK2: TPanel
          AlignWithMargins = True
          Left = 229
          Top = 3
          Width = 220
          Height = 84
          Margins.Left = 3
          Margins.Top = 3
          Margins.Right = 3
          Margins.Bottom = 3
          Align = alClient
          BevelOuter = bvNone
          Color = 2435633
          ParentBackground = False
          ParentColor = False
          TabOrder = 1
          object lblK2V: TLabel
            Left = 14
            Top = 8
            Width = 80
            Height = 32
            Caption = '30 带'
            Font.Charset = GB2312_CHARSET
            Font.Color = 15986150
            Font.Height = -24
            Font.Name = 'Microsoft YaHei UI'
            Font.Style = [fsBold]
            ParentFont = False
            Transparent = True
          end
          object lblK2C: TLabel
            Left = 14
            Top = 44
            Width = 180
            Height = 34
            Anchors = [akLeft, akTop, akRight]
            AutoSize = False
            WordWrap = True
            Caption = '五等分带，带间留 8% 余量'
            Font.Charset = GB2312_CHARSET
            Font.Color = 10852491
            Font.Height = -12
            Font.Name = 'Microsoft YaHei UI'
            ParentFont = False
            Transparent = True
          end
        end
        object pnlK3: TPanel
          AlignWithMargins = True
          Left = 455
          Top = 3
          Width = 220
          Height = 84
          Margins.Left = 3
          Margins.Top = 3
          Margins.Right = 3
          Margins.Bottom = 3
          Align = alClient
          BevelOuter = bvNone
          Color = 2435633
          ParentBackground = False
          ParentColor = False
          TabOrder = 2
          object lblK3V: TLabel
            Left = 14
            Top = 8
            Width = 80
            Height = 32
            Caption = '0.73 档'
            Font.Charset = GB2312_CHARSET
            Font.Color = 15986150
            Font.Height = -24
            Font.Name = 'Microsoft YaHei UI'
            Font.Style = [fsBold]
            ParentFont = False
            Transparent = True
          end
          object lblK3C: TLabel
            Left = 14
            Top = 44
            Width = 180
            Height = 34
            Anchors = [akLeft, akTop, akRight]
            AutoSize = False
            WordWrap = True
            Caption = 'R1 读数 vs 记录档位'
            Font.Charset = GB2312_CHARSET
            Font.Color = 10852491
            Font.Height = -12
            Font.Name = 'Microsoft YaHei UI'
            ParentFont = False
            Transparent = True
          end
        end
        object pnlK4: TPanel
          AlignWithMargins = True
          Left = 681
          Top = 3
          Width = 220
          Height = 84
          Margins.Left = 3
          Margins.Top = 3
          Margins.Right = 3
          Margins.Bottom = 3
          Align = alClient
          BevelOuter = bvNone
          Color = 2435633
          ParentBackground = False
          ParentColor = False
          TabOrder = 3
          object lblK4V: TLabel
            Left = 14
            Top = 8
            Width = 60
            Height = 32
            Caption = '2 路'
            Font.Charset = GB2312_CHARSET
            Font.Color = 15986150
            Font.Height = -24
            Font.Name = 'Microsoft YaHei UI'
            Font.Style = [fsBold]
            ParentFont = False
            Transparent = True
          end
          object lblK4C: TLabel
            Left = 14
            Top = 44
            Width = 180
            Height = 34
            Anchors = [akLeft, akTop, akRight]
            AutoSize = False
            WordWrap = True
            Caption = 'R1 固定阈值 / R2 逐带 Otsu'
            Font.Charset = GB2312_CHARSET
            Font.Color = 10852491
            Font.Height = -12
            Font.Name = 'Microsoft YaHei UI'
            ParentFont = False
            Transparent = True
          end
        end
      end
      object pnlRow1: TPanel
        AlignWithMargins = True
        Left = 0
        Top = 102
        Width = 904
        Height = 250
        Margins.Left = 0
        Margins.Top = 6
        Margins.Right = 0
        Margins.Bottom = 6
        Align = alTop
        BevelOuter = bvNone
        Color = 1974824
        ParentBackground = False
        ParentColor = False
        TabOrder = 1
        object pnlBigA: TPanel
          AlignWithMargins = True
          Left = 0
          Top = 0
          Width = 440
          Height = 244
          Margins.Left = 0
          Margins.Top = 0
          Margins.Right = 6
          Margins.Bottom = 0
          Align = alLeft
          BevelOuter = bvNone
          Color = 2435633
          ParentBackground = False
          ParentColor = False
          TabOrder = 0
          object lblCapA: TLabel
            Left = 0
            Top = 222
            Width = 434
            Height = 22
            Align = alBottom
            Alignment = taCenter
            Caption = '洁净砖'
            Font.Charset = GB2312_CHARSET
            Font.Color = 10852491
            Font.Height = -12
            Font.Name = 'Microsoft YaHei UI'
            ParentFont = False
            Layout = tlCenter
          end
          object imgA: TImage
            Left = 0
            Top = 0
            Width = 434
            Height = 222
            Align = alClient
            Center = True
            Proportional = True
            Stretch = True
          end
        end
        object pnlBigB: TPanel
          AlignWithMargins = True
          Left = 446
          Top = 0
          Width = 458
          Height = 244
          Margins.Left = 0
          Margins.Top = 0
          Margins.Right = 0
          Margins.Bottom = 0
          Align = alClient
          BevelOuter = bvNone
          Color = 2435633
          ParentBackground = False
          ParentColor = False
          TabOrder = 1
          object lblCapB: TLabel
            Left = 0
            Top = 222
            Width = 458
            Height = 22
            Align = alBottom
            Alignment = taCenter
            Caption = '沿缝霉'
            Font.Charset = GB2312_CHARSET
            Font.Color = 10852491
            Font.Height = -12
            Font.Name = 'Microsoft YaHei UI'
            ParentFont = False
            Layout = tlCenter
          end
          object imgB: TImage
            Left = 0
            Top = 0
            Width = 458
            Height = 222
            Align = alClient
            Center = True
            Proportional = True
            Stretch = True
          end
        end
      end
      object pnlRow2: TGridPanel
        AlignWithMargins = True
        Left = 0
        Top = 358
        Width = 904
        Height = 190
        Margins.Left = 0
        Margins.Top = 0
        Margins.Right = 0
        Margins.Bottom = 6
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
        TabOrder = 2
        object pnlSmall1: TPanel
          AlignWithMargins = True
          Left = 0
          Top = 0
          Width = 220
          Height = 190
          Margins.Left = 0
          Margins.Top = 0
          Margins.Right = 6
          Margins.Bottom = 0
          Align = alClient
          BevelOuter = bvNone
          Color = 2435633
          ParentBackground = False
          ParentColor = False
          TabOrder = 0
          object lblCapC: TLabel
            Left = 0
            Top = 168
            Width = 214
            Height = 22
            Align = alBottom
            Alignment = taCenter
            Caption = '初期霉点'
            Font.Charset = GB2312_CHARSET
            Font.Color = 10852491
            Font.Height = -11
            Font.Name = 'Microsoft YaHei UI'
            ParentFont = False
            Layout = tlCenter
          end
          object imgC: TImage
            Left = 0
            Top = 0
            Width = 214
            Height = 168
            Align = alClient
            Center = True
            Proportional = True
            Stretch = True
          end
        end
        object pnlSmall2: TPanel
          AlignWithMargins = True
          Left = 226
          Top = 0
          Width = 220
          Height = 190
          Margins.Left = 0
          Margins.Top = 0
          Margins.Right = 6
          Margins.Bottom = 0
          Align = alClient
          BevelOuter = bvNone
          Color = 2435633
          ParentBackground = False
          ParentColor = False
          TabOrder = 1
          object lblCapD: TLabel
            Left = 0
            Top = 168
            Width = 214
            Height = 22
            Align = alBottom
            Alignment = taCenter
            Caption = '管根霉斑'
            Font.Charset = GB2312_CHARSET
            Font.Color = 10852491
            Font.Height = -11
            Font.Name = 'Microsoft YaHei UI'
            ParentFont = False
            Layout = tlCenter
          end
          object imgD: TImage
            Left = 0
            Top = 0
            Width = 214
            Height = 168
            Align = alClient
            Center = True
            Proportional = True
            Stretch = True
          end
        end
        object pnlSmall3: TPanel
          AlignWithMargins = True
          Left = 452
          Top = 0
          Width = 220
          Height = 190
          Margins.Left = 0
          Margins.Top = 0
          Margins.Right = 6
          Margins.Bottom = 0
          Align = alClient
          BevelOuter = bvNone
          Color = 2435633
          ParentBackground = False
          ParentColor = False
          TabOrder = 2
          object lblCapE: TLabel
            Left = 0
            Top = 168
            Width = 214
            Height = 22
            Align = alBottom
            Alignment = taCenter
            Caption = '空置淋浴间'
            Font.Charset = GB2312_CHARSET
            Font.Color = 10852491
            Font.Height = -11
            Font.Name = 'Microsoft YaHei UI'
            ParentFont = False
            Layout = tlCenter
          end
          object imgE: TImage
            Left = 0
            Top = 0
            Width = 214
            Height = 168
            Align = alClient
            Center = True
            Proportional = True
            Stretch = True
          end
        end
        object pnlSmall4: TPanel
          AlignWithMargins = True
          Left = 678
          Top = 0
          Width = 226
          Height = 190
          Margins.Left = 0
          Margins.Top = 0
          Margins.Right = 0
          Margins.Bottom = 0
          Align = alClient
          BevelOuter = bvNone
          Color = 2435633
          ParentBackground = False
          ParentColor = False
          TabOrder = 3
          object lblCapF: TLabel
            Left = 0
            Top = 168
            Width = 226
            Height = 22
            Align = alBottom
            Alignment = taCenter
            Caption = '浴角重霉'
            Font.Charset = GB2312_CHARSET
            Font.Color = 10852491
            Font.Height = -11
            Font.Name = 'Microsoft YaHei UI'
            ParentFont = False
            Layout = tlCenter
          end
          object imgF: TImage
            Left = 0
            Top = 0
            Width = 226
            Height = 168
            Align = alClient
            Center = True
            Proportional = True
            Stretch = True
          end
        end
      end
      object pbBars: TPaintBox
        Left = 0
        Top = 554
        Width = 904
        Height = 250
        OnPaint = PaintBars
      end
    end
    object pg2: TPanel
      Left = 0
      Top = 0
      Width = 904
      Height = 804
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      ParentBackground = False
      ParentColor = False
      TabOrder = 1
      Visible = False
      object lblP2Cap: TLabel
        Left = 0
        Top = 10
        Width = 800
        Height = 18
        Caption = 'R1 暗斑阈值 / 每张照片的读数 vs 本机复算：五条带逐条比'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -14
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object lblP2Sub: TLabel
        Left = 0
        Top = 34
        Width = 860
        Height = 17
        Caption = '30 带 · 固定阈值 0.55 · 单路判定 < 1 ms · 蓝 = R1 读数，绿 = R2 逐带'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
      end
      object pbGap: TPaintBox
        Left = 0
        Top = 58
        Width = 904
        Height = 320
        Anchors = [akLeft, akTop, akRight]
        OnPaint = PaintGap
      end
      object pbCover: TPaintBox
        Left = 0
        Top = 392
        Width = 904
        Height = 400
        Anchors = [akLeft, akTop, akRight, akBottom]
        OnPaint = PaintCover
      end
    end
    object pg3: TPanel
      Left = 0
      Top = 0
      Width = 904
      Height = 804
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      ParentBackground = False
      ParentColor = False
      TabOrder = 2
      Visible = False
      object lblP3Cap: TLabel
        Left = 0
        Top = 10
        Width = 800
        Height = 18
        Caption = 'R2 逐带 Otsu / 阈值会跟着每一带跑，重霉那张才救得回来'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -14
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object lblP3Sub: TLabel
        Left = 0
        Top = 34
        Width = 860
        Height = 17
        Caption = '每带的 Otsu 阈值（0-255）与两路读数差，差得越大越该给人工复核'
        Font.Charset = GB2312_CHARSET
        Font.Color = 10852491
        Font.Height = -12
        Font.Name = 'Microsoft YaHei UI'
        ParentFont = False
      end
      object sgBands: TStringGrid
        Left = 0
        Top = 58
        Width = 904
        Height = 734
        Color = 2435633
        Anchors = [akLeft, akTop, akRight, akBottom]
        ColCount = 6
        DefaultRowHeight = 22
        FixedCols = 0
        RowCount = 2
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goRangeSelect]
        TabOrder = 0
      end
    end
    object pg4: TPanel
      Left = 0
      Top = 0
      Width = 904
      Height = 804
      Align = alClient
      BevelOuter = bvNone
      Color = 1974824
      ParentBackground = False
      ParentColor = False
      TabOrder = 3
      Visible = False
      object lblP4Cap: TLabel
        Left = 0
        Top = 10
        Width = 800
        Height = 18
        Caption = '闭环 · 读数进工单，工单进台账'
        Font.Charset = GB2312_CHARSET
        Font.Color = 15986150
        Font.Height = -14
        Font.Name = 'Microsoft YaHei UI'
        Font.Style = [fsBold]
        ParentFont = False
      end
      object sgLedger: TStringGrid
        Left = 0
        Top = 40
        Width = 904
        Height = 520
        Color = 2435633
        Anchors = [akLeft, akTop, akRight]
        ColCount = 5
        DefaultRowHeight = 22
        FixedCols = 0
        RowCount = 2
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goRangeSelect]
        TabOrder = 0
      end
      object memNote: TMemo
        Left = 0
        Top = 572
        Width = 904
        Height = 220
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
