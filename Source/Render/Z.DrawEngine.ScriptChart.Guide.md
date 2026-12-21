# Z.DrawEngine.ScriptChart 脚本使用指南

本单元把一段“类 mermaid”的文本脚本变成节点图：解析脚本 → 绑定可选数据表 → 分层布局 → 用 `TChartCanvas` 绘制。同一段脚本既能在 `ccmScreen` 下直接出像素，也能在 `ccmScene` 下与世界坐标一起跟随相机缩放。

适用对象：流程图（`flowchart` / `graph`）、用户流（`userflow`）、块图（`block`）。本单元只覆盖这三族里**模型能表达**的那一部分；不支持的写法不会静默丢弃，而是记入 `Warnings`。

一句话原则：**脚本是拓扑的唯一真相。** `Render()` 每次调用都会重新解析脚本；`Nodes[]` / `Edges[]` / `Groups[]` 只供检视、布局查询与拾取，不要在外部改它们——改了下一次 `Render` 也会被脚本覆盖回来。

---

## 1. 最小可用例子

脚本（UTF-8，换行用 LF 或 CRLF 都可以）：

```text
flowchart TD
  A[下单] --> B{有库存?}
  B -->|是| C[(仓库台账)]
  B -- 否 --> D[通知客户]
  note "订单处理主流程"
```

FPC / Delphi 代码：

```pascal
uses
  SysUtils, Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Data, Z.DrawEngine.ScriptChart;

var
  Chart: TScriptChart;
  Raster: TMRaster;
  Presenter: TDrawEngine_Raster;
  Engine: TDrawEngine;
  Frame: TRectV2;
begin
  Chart := TScriptChart.Create;
  Raster := NewRaster();
  Presenter := TDrawEngine_Raster.Create;
  try
    Chart.ApplyTheme('learn');
    if not Chart.LoadScriptFile('order.sc') then
      raise Exception.Create(Chart.LastError);
    if not Chart.Parse then
      raise Exception.Create(Chart.LastError);

    Raster.SetSize(900, 600, RColor(255, 255, 255, 255));
    Presenter.SetWorkMemory(Raster);
    Engine := Presenter.Engine;
    Engine.ViewOptions := [];
    Engine.SetDrawBounds(900, 600);

    Frame := ChartRect(0, 0, 900, 600);
    if not Chart.Render(Engine, Frame, ccmScreen) then
      raise Exception.Create(Chart.LastError);
    Engine.Flush;
    Raster.SaveToFile('order.png');
  finally
    Presenter.Free;
    Raster.Free;
    Chart.Free;
  end;
end;
```

要点：

- `Parse` 只解析 + 绑数据，不排版；`Render` 内部会重新走一遍“解析 → 布局 → 绘制”。想先拿警告再做决定，就先调 `Parse` 看 `Warnings`。
- `ARect` 是**目标坐标模式下的矩形**。`ccmScreen` 传像素矩形；`ccmScene` 要先经 `Engine.ScreenToScene` 换算（见第 10 节）。
- 脚本和数据表都不产生任何节点时，`Render` 返回 `False`，`LastError` 为 `nothing to lay out: the script and the data table produced no nodes`。

---

## 2. 脚本语句一览

| 语句 | 例子 | 作用 |
| --- | --- | --- |
| 头部 | `flowchart TD` / `graph LR` / `userflow` / `block-beta` | 选方言与方向，**只能出现一次且必须在第一条语句** |
| 方向语句 | `direction RL` | 覆盖方向（仅当 API 没显式设过 `Direction`） |
| 节点 | `A[标签]` / `B` / `C@{shape: diamond, label: "?"}` | 声明节点及形状、标签 |
| 边 | `A --> B` / `A -- 是 --> B` / `A <--> B` | 连边、带标签、带样式 |
| 链与扇 | `A --> B --> C` / `A & B --> C & D` | 链式与多源多目标 |
| 分组 | `subgraph api [API 层]` … `end` | 子图方框，可嵌套 |
| 注记 | `note "图注"` / `note A: 说明` | 图表 caption 或节点下方小字 |
| 注释 | `%% 说明` | 整行尾部丢弃 |
| 多语句 | `A --> B; B --> C` | 一行多条语句 |

不支持的指令（`title`、`columns`、`classDef`、`class`、`style`、`linkstyle`、`click`、`acctitle`、`accdescr`、子图内的 `direction`）**只产生警告、不中断解析**，具体文案见第 13 节。

---

## 3. 头部与方言

```text
flowchart TD
graph LR
userflow            %% 也接受 user-flow / user_flow
block               %% 也接受 block-beta / block_beta
```

头部后面可以跟一个方向 token：`TD`、`TB`、`BT`、`LR`、`RL`。其它 token 会被忽略并警告 `header token "..." ignored`。

不同方言的默认值：

| 方言 | 默认方向 | 默认路径 | 无括号节点的默认形状 |
| --- | --- | --- | --- |
| `flowchart` / `graph`（`sckFlowchart`） | TD | curve | 矩形 |
| `userflow`（`sckUserFlow`） | LR | curve | 圆角 |
| `block`（`sckBlock`） | TD | elbow（折线） | 矩形 |

三条容易踩的规则：

1. **没有头部也合法。** 此时按 `Kind` 属性的当前值推导默认（`Kind` 默认 `sckFlowchart`），不会报错。
2. **头部必须出现在第一条非空语句。** 若前面已经有语句，再写头部就是硬错误 `the diagram header must be the first statement`（重复写第二个头部同样报这个错）。
3. **`userflow` 的圆角默认只对“裸节点”生效。** 一旦写了 `A[文本]` 这种方括号，形态就被钉成矩形；想要圆角又想要自定义标签，写 `A("文本")`。

`direction` 语句的优先级低于 API：

```pascal
Chart.Direction := scdLeftRight;   // 只要写过这个属性，脚本里的方向就不再起作用
```

原因是 `Direction` / `Route` 的 setter 会把“用户已显式设定”标志置位，头部的方向 token 与 `direction` 语句都只在标志未置位时才改值。`Kind` 没有这个标志：直接改 `Kind` 后下一次 `Parse` 会按新方言重算方向/路径的默认（除非方向/路径已被显式设过）。

---

## 4. 节点：id 与形状

### 4.1 形状写法

节点 id 后面紧跟括号对就表示形状 + 标签：

| 写法 | 形状枚举 | 说明 |
| --- | --- | --- |
| `A[文本]` | `snsRect` | 矩形（默认） |
| `A(文本)` | `snsRound` | 圆角 |
| `A([文本])` | `snsStadium` | 胶囊 / 起止符 |
| `A((文本))` | `snsCircle` | 圆 |
| `A{文本}` | `snsDiamond` | 菱形 / 判断 |
| `A{{文本}}` | `snsHexagon` | 六边形 |
| `A[/文本/]`、`A[\文本\]` | `snsParallelogram` | 平行四边形 / 数据 |
| `A[[文本]]` | `snsSubroutine` | 子程序（双竖线框） |
| `A[(文本)]` | `snsCylinder` | 圆柱 / 数据库 |
| `A>文本]` | `snsParallelogram` + 警告 | mermaid 的旗形，模型没有对应轮廓 |

旗形会降级并明确报告：

```text
warning: line 10: node "I": the flag box is drawn as a parallelogram, which is the nearest silhouette the model has
```

### 4.2 标签

- 可以用双引号包住，引号内的 `]`、`;`、`|` 都不会被当成结构字符：`A["x ] y"]`。
- 引号内用 `""` 表示一个真正的双引号：`A["say ""hi"""]` → `say "hi"`。
- 引号标签后面必须紧跟对应的收尾符，否则报 `node "A": missing "]" after quoted label`；引号没闭合报 `node "A": unterminated quoted label`；括号没闭合报 `node "A": missing "]"`。
- 不写标签时，显示的就是 id（`DisplayLabel`）。

### 4.3 `id[]`：把标签与形状交给数据表

```text
n1[] --> n2
```

空括号表示“这一行的标签和形状由数据表决定”。实现上只有**非矩形**括号形态才把形状钉住（`ShapeExplicit := Shape <> snsRect`），所以 `id[]` 既可以被数据表的 `shape` 列改写，也可以被 `label` 列改写；而 `A{...}` 这种菱形写法会钉住形状，数据表只能用 `DataOverridesScript := True` 强行覆盖。

### 4.4 Mermaid 11 属性块

```text
A@{ shape: diamond, label: "有库存?" }
B@{ shape: cylinder, label: "台账" }
```

- 只认 `shape` 与 `label` 两个键；其余键聚合成一条警告：`node "A": attribute(s) icon, pos are not supported and were ignored`。
- `shape=` 的名字比括号写法更宽松：`rect/rectangle/proc/process`、`rounded/round/event`、`stadium/pill/terminal`、`circle/circ`、`diamond/decision/question/dq`、`hexagon/prepare`、`lean-r/lean-l/parallelogram/in-out/io`、`subroutine/framed/subproc/fr-rect`、`cyl/cylinder/database/db/disk`。
- `doc` / `document` / `text` 会画成矩形并警告：`node "A": shape "doc" is drawn as a rectangle, the model has no document silhouette`。
- 完全不认识的名字：`node "A": unknown attribute shape "blob", a rectangle is drawn`。
- 属性块没闭合 → `node "A": unterminated attribute block`；引号值没闭合 → `node "A": unterminated quoted value in the attribute block`。

### 4.5 id 的合法字符

id 读到下列字符就结束：空格、`[ ( { ] ) }`、`&`、`;`、`|`、`"`、`<`、`>`、`@`，以及箭头开头（`--`、`-.`、`->`、`==`）。所以 id 不能含空格和这些符号；需要这些字符时放在标签里。

### 4.6 标签规范化（自动）

脚本里的文本常带 HTML 片段，解析完统一处理一次：

- `<br>`、`<br/>` → 真正的换行（`#10`）。
- 白名单标签被剥掉（保留文字）：`b i u em strong code small span font center div p mark s sub sup tt pre`。
- 带属性的白名单标签也认，比如 `<span class=x>字</span>` 保留 `字`。
- 不是标签的尖括号原样保留，例如 `<string>`、`<3`。
- 只对**脚本**提供的节点标签、节点注记、边标签、组标题生效；数据表里的文本按原样绘制，不做 HTML 处理，渲染时按 `#10` 断硬行。

节点标签里的 `\n` **不会**被展开（只有 `note` 文本会，见下一节）。需要在标签里换行就用 `<br>`。

---

## 5. 边：箭头族

同一个 `--` / `==` / `-.` 前缀下，按最长匹配优先。

| 写法 | 样式 | 有箭头 | 标签位置 |
| --- | --- | --- | --- |
| `A --> B` | 实线 | 是 | — |
| `A --- B` | 实线 | 否 | — |
| `A --o B` / `A --x B` | 实线 | 否 | — |
| `A -- 文本 --> B` | 实线 | 是 | 文本在箭头里 |
| `A -- 文本 --- B` | 实线 | 否 | 文本在箭头里 |
| `A -->\|文本\| B` | 实线 | 是 | 文本在 `\|...\|` 里 |
| `A ==> B` | 粗线 | 是 | — |
| `A === B` | 粗线 | 否 | — |
| `A == 文本 ==> B` | 粗线 | 是 | 文本在箭头里 |
| `A -.-> B` | 虚线 | 是 | — |
| `A -.- B` | 虚线 | 否 | — |
| `A -.-o B` / `A -.-x B` | 虚线 | 否 | — |
| `A -. 文本 .-> B` | 虚线 | 是 | 文本在箭头里 |
| `A <--> B` | 实线 | 双向 | — |
| `A <-- 文本 --> B` | 实线 | 双向 | 文本在箭头里 |

补充规则：

- `A -- B`（两个短横后面既不是 `>` 也不是 `-`）不是合法边，报 `expected an arrow near column N`。
- 箭头内文本与 `|...|` 标签块可以叠加，标签块里的引号会被去掉一层，`""` 还原成 `"`：`A -->|"say ""hi"" now"| B` 显示 `say "hi" now`。标签块没闭合 → `unterminated |edge label|`。
- 链式：`A --> B --> C` 生成 A→B、B→C 两条边，方向沿用当前箭头。
- 扇出扇入：`A & B --> C & D` 生成 2×2=4 条边；`&` 两侧都支持。
- **平行边是允许的**：同一对节点可以有多条边（不同标签/样式各算一条），布局会给它们分配同面的不同槽位（`SrcSlot` / `DstSlot`）。
- 自环 `D --> D` 合法，会绕节点画一圈。
- 边的可见属性：`Style`（`sesSolid` / `sesThick` / `sesDotted`）、`HasArrow`、`Bidirectional`、`LabelText`、`Color`。`LayoutReversed` 只是为破环临时翻转，`BackRouted` 表示这条边被绕到图形外侧走“回流走廊”。

---

## 6. 子图（分组）

```text
flowchart TD
subgraph api [接入层]
  A[网关] --> B[鉴权]
end
subgraph core ["核心服务"]
  B --> C[订单]
  subgraph inner [内部]
    C --> D[库]
  end
end
```

- 两种写法等价：`subgraph api [标题]` 与 `subgraph api "标题"`；只写 `subgraph api` 时标题就是 id。
- `subgraph` **必须有名字**，否则硬错误 `subgraph without a name`。
- 支持嵌套，靠 `end` 出栈；`end` 比 `subgraph` 多 → 警告 `"end" without an open subgraph`；结束时还有没关的 → 警告 `N subgraph(s) were not closed with "end"`（这条没有行号前缀）。
- **归属只看声明位置**：在 `subgraph` 之内声明的节点属于该组，之前声明过、之后在组里被引用的节点**不**改归属。所以“组外节点被组框住一半”是预期效果，不是渲染错误。
- 组框几何由成员节点与子组矩形并集算出，向外留 14 单位边距，顶部再留 20 单位给标题条。
- 组的可见属性：`ID`、`Title`、`Depth`（绘制顺序）、`Rect`、`HasRect`；`DrawGroupBoxes := False` 可以只画节点不画框。

---

## 7. 注记（caption 与节点小字）

三种写法：

```text
note "整张图的图注"
note A: 这个节点的补充说明
note A 这个节点的补充说明        %% 不带冒号也行
```

- `note "..."` → 图表 caption，画在画框底部的注记条里；多行 `note "..."` 会以空格拼接成一条。
- `note <id> ...` / mermaid 的 `note <id>: ...` → 挂在节点上，画在标签下方的灰色小字；同一个节点多条注记用换行叠加。
- 注记文本会展开转义：`\n` → 换行，`\t` → 两个空格。所以 `note A: 第一行\n第二行` 是两行。
- 节点注记是**排队**的，可以写在节点声明之前；结束时找不到节点 → 警告 `note for unknown node "Z" was ignored`（无行号）。
- mermaid 的顺序图写法只做降级处理：`note left of A` / `note right of A` / `note over A` 会把文本挂到 A，并警告 `note side "left" is not modelled: the text was attached to node "C" instead`。
- `note A, B: 文本` 只给第一个节点，并警告 `note spans several nodes: only "A" got the text`。
- 空文本：`note for "B" has no text and was ignored`；整行只有 `note`：`"note" without any text was ignored`。

API 侧的对应物：

- `ChartNote`（属性）、`ShowChartNote`、`GetChartNoteRect`（上次渲染在图注条里的矩形，mode 单位）。
- `AnnotationCount` / `Annotations[i]`：每条节点注记的文字与矩形，可直接做 tooltip 命中。
- 脚本里写过 caption 时，`Parse` 会先清掉旧值再重新生成；通过属性设的 caption 在脚本没提及时保留。

---

## 8. 数据表绑定

数据表是 `TChartDataTable`（`Z.DrawEngine.Chart.Data`），CSV / 代码构造都行：

```pascal
Chart.LoadDataCSVFile('order.csv');       // 也支持 LoadDataCSVText
```

列名**大小写不敏感**（`SameText` 比较，不 trim 列名本身），可以有多个别名。按节点 id 匹配行（id 列的值 `Trim` 后与节点 id 精确比较）。

### 8.1 节点列

| 用途 | 接受的列名 | 行为 |
| --- | --- | --- |
| 主键 | `id`、`node`、`nodeid`、`node_id` | 用来匹配节点 |
| 标签 | `label`、`name`、`text`、`title` | 非空且（脚本没显式给标签 或 开了覆盖）时替换 |
| 形状 | `shape`、`form` | 名字见 8.3 |
| 分组 | `group`、`subgraph`、`lane` | 节点没有组 或 开了覆盖时进组（组不存在则新建） |
| 填充 | `fill`、`fillcolor`、`fill_color` | 颜色解析失败就忽略这一格 |
| 边框 | `stroke`、`bordercolor`、`border_color` | 同上 |
| 文字色 | `color`、`textcolor`、`text_color`、`fontcolor` | 同上 |
| 注记 | `note`、`notes`、`desc`、`description`、`memo`、`hint`、`tooltip`、`tip`、`comment` | 注记从不替代标签 |
| 排序键 | `order`、`sort`、`sortorder`、`sort_order`、`sequence`、`seq`、`priority` | 数字，供 `Ordering := scoData` 用 |

颜色值接受 `#RGB`（每 nibble 翻倍）、`#RRGGBB`、`#RRGGBBAA`，或名字：`black`、`white`、`red`、`green`、`blue`、`orange`、`yellow`、`gray`、`grey`、`transparent`。名字色是固定的品牌色（例如 `red` = `#E15759`），不是纯红。

匹配成功时节点会记住行号 `DataRow`（没匹配上是 -1），便于“点方框 → 跳记录”。

### 8.2 边列

| 用途 | 接受的列名 |
| --- | --- |
| 起点 | `from`、`source`、`src` |
| 终点 | `to`、`target`、`dst` |
| 标签 | `edgelabel`、`edge_label`、`edge`、`transition`、`action` |
| 样式 | `style`、`line`、`linestyle`、`line_style` |
| 是否有箭头 | `arrow`、`directed`（布尔，默认真） |
| 颜色 | `edgecolor`、`edge_color`、`linecolor` |

`style` 只认 `thick`/`bold`、`dotted`/`dashed`，其它按实线。

**导入的边界很明确**：

- `ImportDataEdges`（默认 True）为真时，表里每一对 `from`/`to` 都会建边；脚本里已有的同一对节点只做**合并**（补标签、补颜色），**不改变脚本给的样式与箭头**——样式/箭头只有在数据表“新建”那条边时才生效。
- `ImportDataEdges := False` 就只用表里的节点列，不碰边。
- 节点侧的覆盖规则统一由 `DataOverridesScript` 控制：默认 False 表示“脚本优先，表只填空”；True 表示“表覆盖脚本”。每组字段各有自己的“显式标志”（标签、形状、填充、边框、文字色、注记、边颜色），所以“脚本优先”只在对应字段确实由脚本给出时才拦。

### 8.3 数据表里的形状名

`shape` 列接受：`rect`/`box`/`square`、`round`/`rounded`/`roundrect`、`stadium`/`pill`、`circle`/`ellipse`、`diamond`/`rhombus`/`decision`、`hexagon`、`parallelogram`/`data`、`subroutine`/`subprocess`、`cylinder`/`db`/`database`/`storage`/`disk`。不认识的按当前形状不动。

> 注意名字歧义：**`data` 指的是平行四边形**，圆柱要用 `cylinder`/`storage`/`db` 系。属性块里的 `shape:` 用的又是另一套更宽松的 mermaid 名字（见 4.4），两处不能混用。

---

## 9. 主题

```pascal
Chart.ApplyTheme('learn');           // 名字预设，未知名字回退 light
Chart.ApplyThemeObject(MyTheme);     // 把内容灌进现有对象，宿主持有的引用仍有效
```

`TScriptChartTheme.Preset` 只有 `light`、`dark`、`blueprint`、`paper`、`learn` 五套真实配色；给了别的名字时**配色退成 light，但 `Theme.Name` 会保留你传入的字符串**（方便日志/页脚记录“本来想用什么”）。所以要判断“这个名字是否真的存在”，请用固定清单校验，不要靠 `Theme.Name` 反查。

字段：

| 字段 | 作用 |
| --- | --- |
| `Name` | 主题名 |
| `Background` | 画布底色（`DrawBackground`） |
| `NodeFill` / `NodeStroke` / `NodeText` / `NodeStrokeWidth` | 节点默认配色与边框宽 |
| `EdgeColor` / `EdgeWidth` / `EdgeLabelColor` / `EdgeLabelBackground` | 连线与边标签 |
| `NoteText` / `NoteBackground` | 节点注记与图表 caption |
| `GroupText` / `GroupStrokeWidth` / `GroupFillAlpha` | 组框标题、边框、填充透明度 |
| `FontSize` | 节点标签字号（设计单位），默认 14 |
| `CornerRadius` | 圆角节点/组框圆角，默认 6 |
| `Palette` | 12 个强调色，供组框与节点着色 |

宿主已经有图表主题时，用 `TScriptChartTheme.FromChartTheme(ChartTheme)` 映射过来，图表与图不会各走各的配色。映射时 `GroupFillAlpha` 按背景亮度定：背景偏暗用 0.16，偏亮用 0.10。主题跟随脚本里的 `theme:` 是**不支持的**——脚本只描述拓扑与文字，配色走 API（`theme:` 这类键属于演示宿主自己的页面元数据）。

---

## 10. 布局、适配与坐标

### 10.1 布局阶段

解析完成后依次做：破环（`LayoutReversed`）→ 最长路径分层（`Rank`）→ 层内排序（`Order`）→ 分层摆放 → 组框计算 → 边路由（同面多边分配槽位，回流边绕外侧）→ 内容包围盒。

### 10.2 间距参数（默认值）

| 属性 | 默认 | 含义 |
| --- | --- | --- |
| `NodeGap` | 34 | 同层相邻节点间距 |
| `RankGap` | 54 | 层间距 |
| `PaddingX` / `PaddingY` | 14 / 9 | 节点内边距 |
| `MinNodeWidth` / `MinNodeHeight` | 64 / 36 | 节点最小尺寸 |
| `MaxLabelWidth` | 170 | 标签折行宽度，最宽一行决定节点宽度 |
| `ContentMargin` | 10 | 内容四周留白 |
| `AutoFit` | True | 内容等比缩放到 `Render` 给的矩形 |
| `MaxFitScale` | 2.0 | 放大上限（内容很小时不会无限撑大） |
| `MinFontSize` | 7.5 | 缩放后字号低于它就停止缩小（宁可裁切） |
| `FitMargin` | 8 | 适配留白 |
| `EdgePickTolerance` | 6 | 边的拾取容差（设计单位） |
| `OrderSweeps` | 4 | 重心排序迭代次数 |

### 10.3 层内排序

| `Ordering` | 行为 |
| --- | --- |
| `scoAuto`（默认） | 重心迭代，保留交叉数最少的一版；结果在 `CrossingCount` / `LastCrossings` |
| `scoDeclaration` | 按脚本声明顺序 |
| `scoData` | 按数据表 `order` 列（`OrderKey`），没有键的按声明顺序 |

`OrderSweeps := 0` 等价于“别动声明顺序”。

### 10.4 坐标模式

- `ccmScreen`：`ARect` 是像素矩形，直接从左上角开始铺。
- `ccmScene`：`ARect` 是世界坐标矩形；绘制内容随相机 `Scale` / `Offset` 一起缩放。用 `Engine.ScreenToScene(ScreenRect)` 得到矩形，渲染后可用 `ModeToDesign` / `DesignToMode` / `RectToMode` 做双向换算。
- `LastLayout` 给出 `ContentRect`（内容本身）、`RenderRect`（实际用到的矩形）、`FitScale`、`Clipped`。`Clipped = True` 表示为了保住 `MinFontSize` 而放弃了完整适配，此时应该放大画框或减内容。

---

## 11. 拾取（点击 / 悬停 / 拖拽）

```pascal
Pick := Chart.PickAtScreen(Engine, MousePoint);        // 引擎/屏幕坐标（scene 下会先过相机）
if Pick.Hit and (Pick.Kind = spkNode) then
  Select(Pick.Node);
```

- `PickAtDesign(P, EdgeTolerance = -1)`：设计单位命中；`-1` 表示用 `EdgePickTolerance`。
- `PickAtMode(P, AMode, ...)`：上次渲染的 mode 单位，`AMode` 必须等于 `LastMode`，否则适配变换不成立会打偏。
- `PickAtScreen(Engine, P, ...)`：引擎坐标，scene 模式先套相机。
- `NodeAtModePoint(P, AMode)` / `NodeAtDesignPoint(P)`：只要节点，不要边和组。
- 优先级：**节点 > 边 > 组**；多个节点重叠时最后绘制（最上层）的赢。`Distance` 是设计单位，落在框内为 0。
- `LastPick` 保存最近一次结果；`Pick.Kind = spkNone` 表示空点。
- `NodeRect(id)` 取节点框；`NodeByName[id]` 取节点对象（不存在返回 `nil`）。

---

## 12. 诊断

- `LastError`：只有硬错误才非空，格式 `line N: 消息`；文件级错误没有行号（如 `script file not found: ...`）。
- `Warnings`：`TCore_StringList`，每条形如 `line N: 消息`（少数全局警告没有行号）。
- `LastDiagnostics`：一段多行文本，适合直接打到日志（下面是示意，数值已省略）：

```text
scriptchart mode=screen
  kind=flowchart direction=TD route=curve
  rect=(0.0,0.0,900.0,600.0)
  content=(...)
  fit=1.234 font=17.3 clipped=False
  nodes=4 edges=3 groups=1 ranks=3
  order=auto sweeps=4 crossings=0 notes=2 chartnote=1
    #0 A shape=rect rank=0 order=0 rect=(...)
  warning: line 10: ...
```

节点明细最多列 40 个，其余折叠成 `... N more node(s)`。

- `RenderCount`、`LastMode`、`ContentBounds`、`LastLayout` 都是渲染后的状态快照。
- 单元级名字助手（也用于数据表与诊断）：`ScriptChartShapeName` / `FromName`、`ScriptChartDirectionName` / `FromName` / `IsValid`、`ScriptChartRouteName` / `FromName` / `IsValid`、`ScriptChartKindName` / `FromName` / `IsValid`、`ScriptChartOrderingName` / `FromName` / `IsValid`。`FromName` 认不出时返回传入的 `Default`；要拒绝拼写错误先用 `IsValid`。

---

## 13. 错误与警告清单

硬错误（解析中止，`Parse` 返回 False）：

| 消息 | 触发条件 |
| --- | --- |
| `the diagram header must be the first statement` | 头部出现在语句之后，或写了第二个头部 |
| `subgraph without a name` | `subgraph` 后面没有 id |
| `node "X": missing "]"`（也可能是 `")"`、`"}"`） | 括号没闭合 |
| `node "X": unterminated quoted label` | 引号标签没闭合 |
| `node "X": missing "]" after quoted label` | 引号标签后没跟收尾符 |
| `node "X": unterminated attribute block` | `@{...}` 没闭合 |
| `node "X": unterminated quoted value in the attribute block` | 属性值引号没闭合 |
| `unterminated \|edge label\|` | `\|` 标签块没闭合 |
| `cannot read a node near column N` | 语句开头读不出节点 |
| `expected an arrow near column N` | 两节点之间没有合法箭头 |
| `expected a target node near column N` | 箭头后面读不出节点 |

非致命警告（解析继续）：

| 消息 | 触发条件 |
| --- | --- |
| `header token "X" ignored` | 头部后面跟了不认识的方向 token |
| `N subgraph(s) were not closed with "end"` | 有子图没关（无行号） |
| `"end" without an open subgraph` | 多余的 `end` |
| `note side "left" is not modelled: ...` / `note spans several nodes: ...` / `note for "X" has no text and was ignored` / `note for unknown node "X" was ignored` / `"note" without any text was ignored` / `empty chart note was ignored` | 注记降级 |
| `node "X": the flag box is drawn as a parallelogram, ...` | 旗形节点 |
| `node "X": shape "doc" is drawn as a rectangle, ...` | 文档形 |
| `node "X": unknown attribute shape "Y", a rectangle is drawn` | 属性块形状不认识 |
| `node "X": attribute(s) k1, k2 are not supported and were ignored` | 属性块多余键 |
| `the "columns" grid directive is not supported; layered placement is used` | `columns` |
| `"classdef" styling is not supported; use the data table`（`class`/`style`/`linkstyle` 同） | 样式指令 |
| `"click" is not supported and was ignored`（`title`/`acctitle`/`accdescr` 同） | 交互/标题指令 |
| `per-subgraph "direction" is ignored: the chart keeps one direction` | 子图里的 `direction` |
| `unknown direction "X" in a direction statement` | 顶层 `direction` 词不认识 |

---

## 14. 已知限制（都是设计取舍，不是缺陷）

1. **不能改模型。** 脚本每次重新解析，外部改 `Nodes[].Rect` 之类的字段会在下次 `Render` 时被覆盖。要持久改样式请改主题或数据表。
2. **只有一套方向。** 子图不能有自己的 `direction`；出现就警告并保持全局方向。
3. **没有富文本。** `<b>` 之类只剥标签不渲染粗体；`<br>` 只用来断行。
4. **没有样式指令。** `classDef` / `style` / `linkstyle` / `class` 全部警告，节点颜色请走数据表或主题。
5. **`columns` 不实现。** 布局永远按分层摆放。
6. **旗形、文档形只有近似。** 分别降级为平行四边形、矩形，并明确警告。
7. **注记没有方位概念。** `note left of` / `right of` / `over` 一律挂到节点正面。
8. **边标签可能压到节点。** 标签放在线段锚点处，密集扇出时不会自动避让；把标签写短，或改成 `-->|...|` 并适当加大 `NodeGap`。
9. **平行边视觉上不可区分。** 模型允许同对节点多条边，但只按槽位错开锚点，不会像 mermaid 那样标注边的序号。
10. **深色填充上的节点注记对比度有限。** 注记颜色取 `NoteText`，不随节点填充反色；给深色节点配注记时把 `NoteText` 调亮或给 `NoteBackground` 加底。
11. **数据表的文本不剥 HTML。** 只有脚本来源的文本会走规范化，表里请直接写纯文本与显式换行。
12. **一组数据行只能服务一条节点。** id 列第一个匹配行胜出，没有“一个 id 多行合并”的语义。

---

## 15. 给“由模型生成脚本”的建议

- 让模型只写**拓扑 + 短标签**，颜色、形状微调放数据表，这样脚本可复用、diff 干净。
- 强制脚本第一行就是头部；不要中途再写 `flowchart`。
- 中文标签尽量短（`MaxLabelWidth = 170` 会折行，折行后节点变高）。
- 想要圆角用户流就别用 `A[文字]`，用 `A(文字)` 或裸 id。
- 别生成 `classDef` / `style` / `click` / `columns` / `title`——都会被警告丢弃，只会污染日志。
- 边标签优先写在箭头内（`A -- 是 --> B`）而不是 `|是|`，两者等价但前者更不容易漏闭合。

---

## 16. 自己动手验证

`<core-lib>\Render\ScriptChart_test` 是这套语法的回归测试床：

```powershell
cd <core-lib>\Render\ScriptChart_test
$ps = '<Windows>\System32\WindowsPowerShell\v1.0\powershell.exe'
& $ps -NoProfile -ExecutionPolicy Bypass -File .\build.ps1                  # FPC 全量 + Delphi 门禁
& $ps -NoProfile -ExecutionPolicy Bypass -File .\build.ps1 -SkipDelphi -SkipBaseline -Only parse
.\bin\DemoRender.exe --script data\order_flow.sc --out out\order_flow.png --dump
```

`powershell` 不在 PATH 里，必须写全路径（或用 `$ps` 变量）；直接 `.\build.ps1` 会被执行策略拦下。

本文附录里那些示例脚本放在 `work\guide\`（`nodes.sh`、`edges.sh`、`attrs.sh`、`tolerated.sh`、`bind.sh/.csv`、`merge.sh`、`cap.sh`、`head_*.sh`），可以逐条重跑对照。

`DemoRender` 的开关：`--script`、`--data`、`--out`、`--width`、`--height`、`--theme`、`--mode screen|scene`、`--scale`、`--offset`、`--direction`、`--route`、`--order`、`--pick x,y`、`--dump`。`--dump` 会打印节点/边几何与“路由是否穿过无关节点”的审计结果，调布局时最有用。

`ScriptChartProbe.exe` 的套件：`parse`、`layout`、`render`、`data`、`kinds`、`pick`、`note`、`shapefit`、`order`。像素基线在 `logs\png_baseline.txt`，`-UpdateBaseline` 只在确认变化是改进之后才用。

---

## 附录：本文示例的实测结论

本文所有语法示例都在 `ScriptChart_test` 里逐条跑过一遍，以下是当时的输出摘要（可直接复现）：

- 十种括号形态：`parsed: 11 nodes, 9 edges`，只有旗形一条警告。
- 箭头族与 `&` 扇入扇出：`14 edges`，`0 warnings`。
- 属性块 + 注记：`3 nodes, 2 edges`，一条 `note side "left" ...` 警告。
- 容错指令集（`title`/`columns`/`classDef`/`class`/`style`/`linkstyle`/`click`/子图 `direction`/未知方向）：`9 warnings`，全部按第 13 节的文案输出，解析未中断。
- 数据表绑定（`id/label/shape/fill/stroke/note/order/from/to/edgelabel/style`）：中文标签、形状、填充、注记、边标签全部生效；脚本已声明的边保持脚本样式（数据表只补标签/颜色）。
- 头部规则：`A --> B` 之后写 `flowchart LR` → `line 2: the diagram header must be the first statement`（`ScriptChartProbe` 的 `parse` 套件覆盖）。
