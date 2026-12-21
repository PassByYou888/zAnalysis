# 绘制 API · 实测清单与命令成本

> **定位**：把“能调”与“调了好看/调了不炸”分开。每一条都标注是否本机实测（1600×900、Debug Win64、`Binary\_run.log` 里的读数）。
> **边界**：只覆盖 demo 套件真正用到的那一层；`Z.DrawEngine` 的图层、文本排版、平台呈现见 `01_渲染引擎/` 分册。

---

## 第 1 章 三个基础类型

| 类型 | 真实定义 | 用法要点 |
|---|---|---|
| `TVec2` | `array[0..1] of Single` | **不是 record**，取分量用 `V[0] / V[1]`；构造用 `Vec2(x,y)` |
| `TDEColor` | `= TVec4 = array[0..3] of Single` | 分量 0..1，**透明度在 `Col[3]`**；构造用 `C(r,g,b,a)` |
| `TDERect` | 2×2，`R[0,0] R[0,1]` 左上、`R[1,0] R[1,1]` 右下 | 构造用 `RectV2(l,t,r,b)` |

`Common\MotionDemo.Chrome.pas` 提供颜色词表：`BgColor / PanelColor / InkColor / MutedColor / AccentColor(青) / GreenColor / AmberColor / PinkColor / VioletColor`，以及 `Hsv(H,S,V,A=1)` —— 一套页面里的强调色不要越过这几个。

---

## 第 2 章 可用的绘制调用

| 调用 | 签名（实测可用） | 说明 |
|---|---|---|
| 矩形 | `D.FillBox(RectV2(l,t,r,b), Col)` | 一次一个实心矩形，**最便宜的命令** |
| 线段 | `D.DrawLine(Vec2(x1,y1), Vec2(x2,y2), Col, W)` | `W` 1.0–1.8 常用；宽度越大越贵 |
| 圆/椭圆 | `D.FillEllipse(RectV2(l,t,r,b), Col)` | 外接矩形给椭圆；描边圆要自己用折线拼 |
| 提交 | `D.Flush` | 页眉页脚与内容之间刷一次，便于分别计时 |
| 文本 | `TextAt(D, X, Y, MaxWidth, S, Size, Col)` | Chrome 的封装；`MaxWidth` 给窄了会截断，不给会溢出面板 |

**不可依赖**：`D.FillPolygon`。304 点与 400 点的多边形实测花屏、丢面；三角面一律用 `FillBox` 或三条 `DrawLine` 拼。

---

## 第 3 章 命令成本（实测）

单条命令的成本随宽度与重叠变化，量级如下：

| 场景 | 命令数 | 实测耗时 | 折算 |
|---|---|---|---|
| 318 等值线，756 条 `DrawLine` W=1.7 | ≈760 | 3.6 ms（draw+flush） | ≈4.7 µs/条 |
| 319 走廊，240 列 `FillBox` + 240 段折线 + 34 条收敛线 + 迷你图 ≈400 个 `FillBox` | ≈900 | 3.2 ms | ≈3.5 µs/条 |
| 321 本轮链，12 个圆 × 24 段 + 320 段轨迹 W=1.9 | ≈610 | 2.7 ms | ≈4.4 µs/条 |
| 320 纹理，32 256 px 上传 + 一次贴图 | 1 次贴图 | 0.99 ms（含位图转换） | ≈30 ns/px |

**推论（可直接当预算用）**：

- 一帧的“命令预算”约 **800–1200 条**，对应 3–4 ms；再往上就会把 16.7 ms 的帧预算吃掉一半。
- 折线类图表的点数控制在 **≤ 320**；超过就把点抽稀（每 2 点取 1），视觉几乎无损。
- 圆圈描边用 18–24 段就够，24 段以上肉眼看不出差别，只是白花钱。
- 像素级的工作（噪声、场、纹理）**不要走命令**，走栅格（见 `03_纹理与栅格管线.md`），成本从“每像素若干命令”降到“每像素 30 ns + 一次上传”。

---

## 第 4 章 自绘折线图范式

`TChart` 单序列不画线（见坑表 #3），所以 316 之后所有图一律自绘。可复制的骨架：

```pascal
procedure DrawProfile(<workspace> TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  K, Mark: Integer;
  W, H, Xa, Xb, Ya, Yb, YMax, Xm: Single;
begin
  Box  := CellBoxOf(Rc);                      // 去掉标题条与说明条
  Plot := RectV2(Box[0,0]+44, Box[0,1]+14, Box[1,0]-14, Box[1,1]-44);

  YMax := 1;
  for K := 0 to 63 do
    if Hist[K] > YMax then YMax := Hist[K];

  for K := 0 to 2 do                          // 三条网格线 + 刻度值
    begin
      Ya := Plot[1,1] - K * 0.5 * H;
      D.DrawLine(Vec2(Plot[0,0], Ya), Vec2(Plot[1,0], Ya),
        C(0.22,0.30,0.40,0.9), 1);
    end;

  Xa := Plot[0,0];                            // 数据折线，一次一段
  Ya := Plot[1,1] - Hist[0]/YMax*H;
  for K := 1 to 63 do
    begin
      Xb := Plot[0,0] + K/63*W;
      Yb := Plot[1,1] - Hist[K]/YMax*H;
      D.DrawLine(Vec2(Xa,Ya), Vec2(Xb,Yb), C(0.42,0.86,0.92,0.95), 1.8);
      Xa := Xb; Ya := Yb;
    end;

  Mark := ...;                                // 当前参数的游标（琥珀色竖线）
  D.DrawLine(Vec2(Xm,Plot[0,1]), Vec2(Xm,Plot[1,1]), C(1.0,0.72,0.30,0.9), 1.4);
end;
```

四种已经用过的图型，直接挑：

| 图型 | 用在 | 数据形态 |
|---|---|---|
| 折线 + 游标 | 317 runs 对比、321 误差曲线 | 一维序列 64/32 点 |
| 柱状（同色板） | 320 逃逸色带 | 32 个桶，柱色 = 图色板 |
| 阶梯（自绘 0/0.5/1.0 网格） | 316 三角形数 | 单调阶梯 |
| 双条带 + 双序列 | 315 比较计数 | 两条各自的时间轴 |

---

## 第 5 章 页面骨架

```
DrawHeader(D, Ctx, '318 CONTOUR', 'MARCHING SQUARES', 副标题, 眉注, 右上)
CellChrome(D, Lay.StageCell,  AccentColor, '01', '标题', '一行说明')
CellChrome(D, Lay.SignalCell, GreenColor,  '02', '标题', '一行说明')
D.Flush
<内容绘制>
D.Flush
StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'GRID', '值', '注', AccentColor)
... 四张卡
DrawFooter(D, Ctx, 结论句, 右下角汇总)
```

`LabLayout(W,H)` 已经把页面切好：`Content / StageCell（约 61.5% 宽）/ SignalCell / CardRow`，`CellBoxOf(Rc)` 再去掉标题条与说明条。**不要自己算像素**，否则换分辨率就散架。

四张卡片的固定语义（保持可读性）：①规模/输入 ②当前核心量 ③参数/状态 ④本帧耗时 —— 第四张永远给 `A + B = 总` 的分解，如 `0.03 cast / 3.18 draw+flush`。
