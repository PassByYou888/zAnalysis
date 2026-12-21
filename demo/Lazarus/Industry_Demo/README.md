# Industry_Demo — Lazarus 示例套件

Z.Industry.* 行业解决方案演示：制造、质检、纺织、食品、能源、供应链、零售、金融等 187 个行业场景。

本套件在当前平台共收录 187 台 demo，每台都有独立的 `README.md` 与 `screenshot.jpg`；上层的 [demo/README.md](../../README.md) 汇总全部 7 套，仓库根目录的 [README.md](../../../README.md) 底部铺开了全部截图。

## 生成工程与编译

本套件用 PascalMake 脚本 `pmmake.pms` 维护全部 `.dpr/.dproj` 或 `.lpr/.lpi` 工程文件，单元路径全部相对化，不依赖机器上的全局库路径。在本目录执行：

```
pmmake pmmake.pms --build --mode=Release
```

脚本会枚举 `_*\*.lpr`，对缺失工程生成、对已有工程按脚本矫正；可执行文件输出到套件下的 `Binary/`，中间文件输出到 `Temp/lib/`（均不入库）。

## 示例索引

### 297 · industry SPC control room

`_297_Industry_SpcControl` — industry SPC control room. FPC/LCL port of `<demos>`\Industry_Demo\_297_Industry_SpcControl\_297_SpcControlScene.pas.

[查看说明与截图](_297_Industry_SpcControl/README.md)

### 298 · machine-vision gauge

`_298_Industry_VisionGauge` — machine-vision gauge. FPC/LCL port of `<demos>`\Industry_Demo\_298_Industry_VisionGauge\_298_VisionGaugeScene.pas.

[查看说明与截图](_298_Industry_VisionGauge/README.md)

### 299 · Credit scorecard: binning, WOE, logistic fit, score scale, PSI

`_299_Industry_CreditScorecard` — Credit scorecard: binning, WOE, logistic fit, score scale, PSI.

[查看说明与截图](_299_Industry_CreditScorecard/README.md)

### 300 · Retail operations: assortment control, intermittent demand, pricing, basket affinity

`_300_Industry_RetailOps` — Retail operations: assortment control, intermittent demand, pricing, basket affinity.

[查看说明与截图](_300_Industry_RetailOps/README.md)

### 301 · Commerce growth desk

`_301_Commerce_GrowthDesk` — a store does 402,000 sessions a year, 9,085 orders and 96.80 of AOV. Growth last year looked like +8 percent and everyone credited the traffic campaign. The log decomposition says traffic contributed 138 percent of the move, conversion subtracted 75, and basket added 37 - so the campaign bought volume at a worse conversion, and the store is now paying for traffic that converts less well than it did a year ago.

[查看说明与截图](_301_Commerce_GrowthDesk/README.md)

### 302 · Performance and attribution desk

`_302_Finance_PerformanceDesk` — Performance and attribution desk.

[查看说明与截图](_302_Finance_PerformanceDesk/README.md)

### 303 · OEE and plant economics desk

`_303_Ops_OEEPlant` — one shift on a five station line. The shift was planned for 480 minutes, actually ran 420, made 700 pieces against a 0.5 minute ideal cycle, and 665 of them were good. That is an OEE of 69.3 percent, and the three losses behind it are 60 minutes of downtime, 70 minutes of running slower than the ideal cycle, and 17.5 minutes spent making scrap.

[查看说明与截图](_303_Ops_OEEPlant/README.md)

### 304 · earned value and critical path control desk

`_304_Project_EVMControl` — earned value and critical path control desk.

[查看说明与截图](_304_Project_EVMControl/README.md)

### 305 · non life reserving desk

`_305_Insurance_Reserve` — five accident years, five development periods, cumulative paid loss. The oldest year is fully developed; the youngest has one year of payments and four years still to come. The chain ladder turns that triangle into an ultimate per year and an IBNR per year, and the IBNR is the number the balance sheet needs.

[查看说明与截图](_305_Insurance_Reserve/README.md)

### 306 · recurring revenue desk

`_306_SaaS_Subscription` — a company opens the month at 1000 MRR, adds 200 from new logos, expands 150 inside the base, loses 50 to downgrades and 100 to churn, and closes at 1200. Net retention lands on 100 percent, gross retention on 85, and the quick ratio on 2.3 - growth bought for every dollar that leaked.

[查看说明与截图](_306_SaaS_Subscription/README.md)

### 307 · Logistics picking desk

`_307_Logistics_Picking` — a manual pick area of four aisles and six bay sections per aisle, twenty four SKUs, three hundred orders of six lines per day. Pick travel is most of the order labour, so three levers are quantified separately against today's practice: 1. routing - the S-shape most sites run versus 2-opt on the same lines; 2. slotting - fast movers to the front bays, same position pool; 3. batch picking- three orders per trip, so one walk serves eighteen lines.

[查看说明与截图](_307_Logistics_Picking/README.md)

### 308 · support ticket triage desk

`_308_Support_Triage` — four service queues, one thousand tickets a day, 6.5 minutes of agent time each. The model reads Chinese text, sorts the ticket into a queue and reports how sure it is. Tickets it is sure about are answered without an agent; tickets it is unsure about go to a human queue, unchanged.

[查看说明与截图](_308_Support_Triage/README.md)

### 309 · maintenance strategy desk

`_309_Maintenance_Strategy` — five hundred air compressors, a wear-out life of Weibull shape 3.4 and characteristic life 60 months, a planned replacement bill of 1630 and a corrective one of 8220 (part plus eight hours of lost output). The supplier says replace every 18 months. The model says that is not the cheapest interval, and the gap is quantified.

[查看说明与截图](_309_Maintenance_Strategy/README.md)

### 310 · visual inspection desk

`_310_Vision_Inspect` — a panel line runs 12000 units a day and every unit is looked at by a person. A vision station can look at all of them instead, but it flags things: some flags are real defects, some are good parts about to be scrapped. The two mistakes are priced differently - 45 yuan to scrap a good part, 180 yuan to let a defect reach a customer - so the cut-off is not 0.5, it is wherever the money is highest.

[查看说明与截图](_310_Vision_Inspect/README.md)

### 311 · inventory replenishment desk

`_311_Inventory_Replenish` — A SKU moves 60000 units a year at 40 yuan, costs 1200 to place an order and 22 per cent of value to hold. The buyer orders 3000 at a time because that is one month, and keeps no buffer because the aisle is full.

[查看说明与截图](_311_Inventory_Replenish/README.md)

### 312 · peak shaving desk, arithmetic only

`_312_Peak_Shaving` — peak shaving desk, arithmetic only.

[查看说明与截图](_312_Peak_Shaving/README.md)

### 313 · pricing desk, arithmetic only

`_313_Pricing_Desk` — pricing desk, arithmetic only.

[查看说明与截图](_313_Pricing_Desk/README.md)

### 314 · changeover desk, arithmetic only

`_314_Changeover_Desk` — changeover desk, arithmetic only.

[查看说明与截图](_314_Changeover_Desk/README.md)

### 315 · the plant's cash desk, arithmetic only

`_315_Plant_Cash` — the plant's cash desk, arithmetic only.

[查看说明与截图](_315_Plant_Cash/README.md)

### 316 · what a delivery promise costs

`_316_Promise_Desk` — what a delivery promise costs.

[查看说明与截图](_316_Promise_Desk/README.md)

### 317 · the order book and what it settles into

`_317_Order_Book` — the order book and what it settles into.

[查看说明与截图](_317_Order_Book/README.md)

### 318 · twenty-four patches, three ways to judge them, one account

`_318_Patch_Board` — twenty-four patches, three ways to judge them, one account.

[查看说明与截图](_318_Patch_Board/README.md)

### 319 · three trays of aggregate, one camera, one gradation curve

`_319_Gradation_Tray` — three trays of aggregate, one camera, one gradation curve.

[查看说明与截图](_319_Gradation_Tray/README.md)

### 320 · counting the bars in a pile section (VCL)

`_320_Rebar_Count` — counting the bars in a pile section (VCL).

[查看说明与截图](_320_Rebar_Count/README.md)

### 321 · grading a roll of cloth (VCL)

`_321_Fabric_Grade` — grading a roll of cloth (VCL).

[查看说明与截图](_321_Fabric_Grade/README.md)

### 322 · measuring a crack (VCL)

`_322_Crack_Grade` — Three close-up strips of concrete, a hairline crack in each. The width is read column by column out of the mask, corrected for the slope of the crack, and then judged against the limit of the exposure class the inspector picks. The same crack passes class one and fails class two-a; that is the whole point.

[查看说明与截图](_322_Crack_Grade/README.md)

### 323 · how rusty is the steel (VCL)

`_323_Rebar_Photo` — Three patches of rebar surface straight off the truck. Rust is not darker than steel, it is redder than steel, so the mask is built on R minus G and not on brightness; a brightness threshold cannot tell the two apart, and the self test proves it. The share of the patch that is rust sets the grade.

[查看说明与截图](_323_Rebar_Photo/README.md)

### 324 · holes in a knitted panel (LCL port of the VCL scene)

`_324_Fabric_Holes` — holes in a knitted panel (LCL port of the VCL scene).

[查看说明与截图](_324_Fabric_Holes/README.md)

### 325 · the shape of a crack tells you why it opened (LCL port)

`_325_Crack_Shape` — the shape of a crack tells you why it opened (LCL port).

[查看说明与截图](_325_Crack_Shape/README.md)

### 326 · six kinds of fabric fault, sorted by shape not by colour (LCL)

`_326_Defect_Class` — six kinds of fabric fault, sorted by shape not by colour (LCL).

[查看说明与截图](_326_Defect_Class/README.md)

### 327 · how flat a corrugated flute has got (LCL port)

`_327_Corrugated` — how flat a corrugated flute has got (LCL port).

[查看说明与截图](_327_Corrugated/README.md)

### 328 · Rice

`_328_Rice` — Scene for demo 328 - head rice rate from a photograph of a grain bed.

[查看说明与截图](_328_Rice/README.md)

### 329 · Honeycomb

`_329_Honeycomb` — Scene for demo 329 - honeycomb core, seen edge on.

[查看说明与截图](_329_Honeycomb/README.md)

### 330 · Abrasive

`_330_Abrasive` — Scene for demo 330 - coated abrasive grit size.

[查看说明与截图](_330_Abrasive/README.md)

### 331 · Mesh

`_331_Mesh` — Scene for demo 331 - plain-weave screen cloth.

[查看说明与截图](_331_Mesh/README.md)

### 332 · part selection from one sentence

`_332_PartPick` — part selection from one sentence.

[查看说明与截图](_332_PartPick/README.md)

### 333 · the chart board, rebuilt small

`_333_Chart_Board` — the chart board, rebuilt small.

[查看说明与截图](_333_Chart_Board/README.md)

### 333 · hiring shortlist from one sentence

`_333_TalentFit` — hiring shortlist from one sentence.

[查看说明与截图](_333_TalentFit/README.md)

### 334 · four trade documents, one consistency board

`_334_CustomsDoc` — four trade documents, one consistency board.

[查看说明与截图](_334_CustomsDoc/README.md)

### 335 · where the shrinkage comes from, and which line to cut first

`_335_FreshWaste` — where the shrinkage comes from, and which line to cut first.

[查看说明与截图](_335_FreshWaste/README.md)

### 336 · menu engineering on twelve dishes (own implementation, no shared UI unit)

`_336_MenuEng` — menu engineering on twelve dishes (own implementation, no shared UI unit).

[查看说明与截图](_336_MenuEng/README.md)

### 337 · dispatch sequence (port of `<demos>`\Industry_Demo\_337_DispatchSeq)

`_337_DispatchSeq` — dispatch sequence (port of `<demos>`\Industry_Demo\_337_DispatchSeq).

[查看说明与截图](_337_DispatchSeq/README.md)

### 338 · a lab series and the band that hides it (port of `<demos>`\Industry_Demo\_338_LabTrend)

`_338_LabTrend` — a lab series and the band that hides it (port of `<demos>`\Industry_Demo\_338_LabTrend).

[查看说明与截图](_338_LabTrend/README.md)

### 339 · seven days of load forecast, five causes each, and a net number that hides the size of the problem (port of `<demos>`\Industry_Demo\_339_LoadDev)

`_339_LoadDev` — seven days of load forecast, five causes each, and a net number that hides the size of the problem (port of `<demos>`\Industry_Demo\_339_LoadDev).

[查看说明与截图](_339_LoadDev/README.md)

### 340 · a week of freezer temperature, read as a grid instead of a weekly mean

`_340_ColdChain` — a week of freezer temperature, read as a grid instead of a weekly mean.

[查看说明与截图](_340_ColdChain/README.md)

### 341 · call centre staffing: one afternoon hour decides the whole roster

`_341_QueueStaff` — call centre staffing: one afternoon hour decides the whole roster.

[查看说明与截图](_341_QueueStaff/README.md)

### 342 · a month of stoppages as a Pareto, read sideways

`_342_DowntimePareto` — a month of stoppages as a Pareto, read sideways.

[查看说明与截图](_342_DowntimePareto/README.md)

### 343 · garment lay nesting

`_343_CutNest` — A 150 cm roll, 61 pieces in 12 styles. Two readings of the same cut: sort by width and you get 36 rows / 21.05 m / 73.7%; sort by length and you get 37 rows / 20.55 m / 75.5%. More rows, shorter cloth - the row count is the number people quote, the metres are the number you pay for.

[查看说明与截图](_343_CutNest/README.md)

### 344 · pump duty point against a fouling system

`_344_PumpDuty` — pump duty point against a fouling system.

[查看说明与截图](_344_PumpDuty/README.md)

### 345 · the yield cascade

`_345_Yield` — Five steps, every one of them above 97.8 %: 99.2 / 98.6 / 97.9 / 98.4 / 98.1. Multiply them and the line ships 92.4 % of the boards, so 1000 boards means 76 scrap. Nothing on the line is "bad"; the multiplication is.

[查看说明与截图](_345_Yield/README.md)

### 346 · counting tablets that touch

`_346_Pill` — The picture is a real overhead shot: white oblong tablets on a black tray. They touch, so one connected region can hold three tablets. The demo runs the honest chain and keeps every intermediate number:

[查看说明与截图](_346_Pill/README.md)

### 347 · apples on a white belt, graded by colour and by area

`_347_Apple` — apples on a white belt, graded by colour and by area.

[查看说明与截图](_347_Apple/README.md)

### 348 · a sheet that went down crooked, and the row projection that straightens it

`_348_Doc` — a sheet that went down crooked, and the row projection that straightens it.

[查看说明与截图](_348_Doc/README.md)

### 349 · a honeycomb paper core, measured on a real photograph

`_349_Honey` — a honeycomb paper core, measured on a real photograph. Ported from `<demos>`\Industry_Demo\_349_Honey\_349_HoneyScene.pas (VCL).

[查看说明与截图](_349_Honey/README.md)

### 350 · the lay angle of a steel wire rope, measured off a photograph

`_350_Rope` — the lay angle of a steel wire rope, measured off a photograph. Ported from `<demos>`\Industry_Demo\_350_Rope\_350_RopeScene.pas (VCL).

[查看说明与截图](_350_Rope/README.md)

### 351 · a tiled wall: how much of it is joint, and how strong the perspective is

`_351_Tile` — a tiled wall: how much of it is joint, and how strong the perspective is. Ported from `<demos>`\Industry_Demo\_351_Tile\_351_TileScene.pas (VCL).

[查看说明与截图](_351_Tile/README.md)

### 352 · one pain point, three routes

`_352_Steel` — one pain point, three routes. Ported from `<demos>`\Industry_Demo\_352_Steel\_352_SteelScene.pas (VCL).

[查看说明与截图](_352_Steel/README.md)

### 353 · one pain point, three routes, in one window

`_353_Mesh` — one pain point, three routes, in one window.

[查看说明与截图](_353_Mesh/README.md)

### 354 · one pain point, three routes, in one window

`_354_Crack` — one pain point, three routes, in one window.

[查看说明与截图](_354_Crack/README.md)

### 356 · dot gain on press, five routes, one strip

`_356_Halftone` — dot gain on press, five routes, one strip.

[查看说明与截图](_356_Halftone/README.md)

### 357 · flash width on a moulded part, five routes, six zones

`_357_Flash` — flash width on a moulded part, five routes, six zones.

[查看说明与截图](_357_Flash/README.md)

### 358 · coating weight across the web of a lithium electrode, five routes

`_358_Coating` — coating weight across the web of a lithium electrode, five routes.

[查看说明与截图](_358_Coating/README.md)

### 359 · a recommendation ranker for a content feed, five routes

`_359_Recsys` — a recommendation ranker for a content feed, five routes.

[查看说明与截图](_359_Recsys/README.md)

### 360 · the power curve of a wind turbine, five routes

`_360_Wind` — the power curve of a wind turbine, five routes.

[查看说明与截图](_360_Wind/README.md)

### 361 · dissolved gas analysis, five routes, one known truth

`_361_Dga` — dissolved gas analysis, five routes, one known truth.

[查看说明与截图](_361_Dga/README.md)

### 362 · ammonia nitrogen at a wastewater plant, five routes, four hours ahead

`_362_Wwt` — ammonia nitrogen at a wastewater plant, five routes, four hours ahead.

[查看说明与截图](_362_Wwt/README.md)

### 363 · the chilled water setpoint at a data centre, five policies, one year

`_363_Pue` — the chilled water setpoint at a data centre, five policies, one year.

[查看说明与截图](_363_Pue/README.md)

### 364 · the dyehouse recipe, five ways to find one, one colourimeter

`_364_Dye` — the dyehouse recipe, five ways to find one, one colourimeter.

[查看说明与截图](_364_Dye/README.md)

### 365 · thirty district metered areas, ninety nights, five ways to decide whether somebody should go out and dig

`_365_Dma` — thirty district metered areas, ninety nights, five ways to decide whether somebody should go out and dig.

[查看说明与截图](_365_Dma/README.md)

### 366 · a coating line for lithium electrode foil: 1200 metres, 30 lanes, one beta gauge set sixty metres downstream of the die, and a question that costs three thousand yuan to answer by stopping

`_366_Coat` — a coating line for lithium electrode foil: 1200 metres, 30 lanes, one beta gauge set sixty metres downstream of the die, and a question that costs three thousand yuan to answer by stopping.

[查看说明与截图](_366_Coat/README.md)

### 367 · eight medicine cabinets, ninety days, one temperature every half hour, and the only question a pharmacist actually asks: can this batch go out?

`_367_Cold` — eight medicine cabinets, ninety days, one temperature every half hour, and the only question a pharmacist actually asks: can this batch go out?

[查看说明与截图](_367_Cold/README.md)

### 368 · six hundred service desk notes, four kinds of failure, and money

`_368_Ticket` — six hundred service desk notes, four kinds of failure, and money.

[查看说明与截图](_368_Ticket/README.md)

### 369 · forty facings on four shelves, thirty days, one camera frame a minute

`_369_Shelf` — forty facings on four shelves, thirty days, one camera frame a minute.

[查看说明与截图](_369_Shelf/README.md)

### 370 · reading a shelf from photographs

`_370_RealShelf` — reading a shelf from photographs.

[查看说明与截图](_370_RealShelf/README.md)

### 371 · one parking deck, 120 spaces, thirty days, five ways to sell them

`_371_Parking` — one parking deck, 120 spaces, thirty days, five ways to sell them.

[查看说明与截图](_371_Parking/README.md)

### 372 · a rebar shop gets 200 cut lists, all from 12 m stock bars

`_372_Rebar` — a rebar shop gets 200 cut lists, all from 12 m stock bars.

[查看说明与截图](_372_Rebar/README.md)

### 373 · 240 plots of wheat, one season of thirty days, five ways to decide when to water and when to top-dress

`_373_Crop` — 240 plots of wheat, one season of thirty days, five ways to decide when to water and when to top-dress.

[查看说明与截图](_373_Crop/README.md)

### 374 · the arithmetic

`_374_Container` — the arithmetic. A twelve bay, five tier block of sixty containers, and the order the trucks turn up in.

[查看说明与截图](_374_Container/README.md)

### 375 · the arithmetic

`_375_Pothole` — the arithmetic. Three kilometres of city street cut into thirty hundred-metre segments, five years, and five ways of spending the maintenance budget.

[查看说明与截图](_375_Pothole/README.md)

### 376 · the arithmetic

`_376_Net` — the arithmetic. Eighteen floors of scaffold, four faces, seventy-two safety-net panels, and five ways of deciding which of them to look at.

[查看说明与截图](_376_Net/README.md)

### 377 · the window

`_377_Mold` — the window. Layout lives in _377_MoldForm.lfm; the band analysis lives in _377_MoldCore. This unit fills the controls, paints the three charts and writes the evidence files.

[查看说明与截图](_377_Mold/README.md)

### 379 · an inspection console for bare-slope photographs

`_379_Bare` — an inspection console for bare-slope photographs.

[查看说明与截图](_379_Bare/README.md)

### 380 · an inspection console for spalled concrete faces

`_380_Peel` — an inspection console for spalled concrete faces.

[查看说明与截图](_380_Peel/README.md)

### 381 · an inspection console for the curing of concrete faces

`_381_Cure` — an inspection console for the curing of concrete faces.

[查看说明与截图](_381_Cure/README.md)

### 382 · an inspection console for weed encroachment on planted ground

`_382_Weed` — an inspection console for weed encroachment on planted ground.

[查看说明与截图](_382_Weed/README.md)

### 383 · an inspection console for mud on a haul road

`_383_Mud` — an inspection console for mud on a haul road.

[查看说明与截图](_383_Mud/README.md)

### 384 · an inspection console for honeycombing and pitting in concrete

`_384_Honey` — an inspection console for honeycombing and pitting in concrete.

[查看说明与截图](_384_Honey/README.md)

### 385 · an inspection console for standing water on an apron

`_385_Pond` — an inspection console for standing water on an apron.

[查看说明与截图](_385_Pond/README.md)

### 386 · an inspection console for oil staining on a workshop floor

`_386_Oil` — an inspection console for oil staining on a workshop floor.

[查看说明与截图](_386_Oil/README.md)

### 387 · an inspection console for water streaks running down a facade

`_387_Streak` — an inspection console for water streaks running down a facade.

[查看说明与截图](_387_Streak/README.md)

### 388 · an inspection console for defects written on a blackboard face

`_388_Board` — an inspection console for defects written on a blackboard face.

[查看说明与截图](_388_Board/README.md)

### 389 · an inspection console for stains soaked into a carpet face

`_389_Rug` — an inspection console for stains soaked into a carpet face.

[查看说明与截图](_389_Rug/README.md)

### 390 · an inspection console for grease build-up on a commercial range

`_390_Kitchen` — an inspection console for grease build-up on a commercial range.

[查看说明与截图](_390_Kitchen/README.md)

### 391 · an inspection console for graffiti coverage on wall panels

`_391_Doodle` — an inspection console for graffiti coverage on wall panels.

[查看说明与截图](_391_Doodle/README.md)

### 392 · an inspection console for marker ghosting left on a whiteboard

`_392_White` — an inspection console for marker ghosting left on a whiteboard.

[查看说明与截图](_392_White/README.md)

### 393 · shift console: the outer UI rebuilt as a real VCL form

`_393_LlmPlan` — shift console: the outer UI rebuilt as a real VCL form. Four price tiers share a 500 CNY monthly budget; the plan is the mix that keeps weighted quality at 6.97 while the blended price lands at 0.99 CNY/M. All readings come from the run, not from the deck.

[查看说明与截图](_393_LlmPlan/README.md)

### 393 · an inspection console for defects on sawn timber

`_393_Lumber` — an inspection console for defects on sawn timber.

[查看说明与截图](_393_Lumber/README.md)

### 393 · 393 new llmplan - rebuilt from the surviving V

`_393_new_llmplan` — 393 new llmplan - rebuilt from the surviving `<demos>`\_393_LlmPlan demo.

[查看说明与截图](_393_new_llmplan/README.md)

### 394 · an inspection console for algae bloom on a reservoir bank

`_394_Algae` — an inspection console for algae bloom on a reservoir bank.

[查看说明与截图](_394_Algae/README.md)

### 395 · an inspection console for leaf spot on a tobacco crop

`_395_Leaf` — an inspection console for leaf spot on a tobacco crop.

[查看说明与截图](_395_Leaf/README.md)

### 396 · Mud Coat

`_396_MudCoat` — Six site photos are sliced into thirty inspection bands; three routes grade them and the ledger records the cost. All numbers come from the run itself.

[查看说明与截图](_396_MudCoat/README.md)

### 397 · an inspection console for pilling on woven fabric

`_397_Cloth` — an inspection console for pilling on woven fabric.

[查看说明与截图](_397_Cloth/README.md)

### 398 · an inspection console for dry patches on amenity grass

`_398_Turf` — an inspection console for dry patches on amenity grass.

[查看说明与截图](_398_Turf/README.md)

### 399 · an inspection console for leaf litter on a paved walkway

`_399_Litter` — an inspection console for leaf litter on a paved walkway.

[查看说明与截图](_399_Litter/README.md)

### 400 · an inspection console for damp staining on a suspended ceiling

`_400_Ceil` — an inspection console for damp staining on a suspended ceiling.

[查看说明与截图](_400_Ceil/README.md)

### 401 · an inspection console for lying snow on a service road

`_401_Snow` — an inspection console for lying snow on a service road.

[查看说明与截图](_401_Snow/README.md)

### 402 · an inspection console for foxing (brown spotting) on bound paper

`_402_Foxing` — an inspection console for foxing (brown spotting) on bound paper.

[查看说明与截图](_402_Foxing/README.md)

### 403 · how many spare parts to keep

`_403_StockGuard` — A four-panel console over eight spare parts: a KPI strip, a ranked table (order value per part), a "who won" panel, three route pages that recompute the same eight parts under a different service level, and a closing page that writes the order book to a ledger CSV.

[查看说明与截图](_403_StockGuard/README.md)

### 404 · how many people each shift needs

`_404_ShiftPlan` — how many people each shift needs.

[查看说明与截图](_404_ShiftPlan/README.md)

### 405 · the same part, three quotes, where the money goes

`_405_ProcureTco` — the same part, three quotes, where the money goes.

[查看说明与截图](_405_ProcureTco/README.md)

### 406 · what returns cost in margin, and where it comes from

`_406_ReturnLoss` — what returns cost in margin, and where it comes from.

[查看说明与截图](_406_ReturnLoss/README.md)

### 407 · what a pick walk really costs in metres and seconds

`_407_PickRoute` — what a pick walk really costs in metres and seconds.

[查看说明与截图](_407_PickRoute/README.md)

### 408 · who really pays for the electricity in a shared building

`_408_EnergySplit` — who really pays for the electricity in a shared building.

[查看说明与截图](_408_EnergySplit/README.md)

### 409 · which overdue account to chase first

`_409_ReceivableDun` — which overdue account to chase first.

[查看说明与截图](_409_ReceivableDun/README.md)

### 410 · one press, eight jobs, three ways to sequence them

`_410_MoldChange` — one press, eight jobs, three ways to sequence them.

[查看说明与截图](_410_MoldChange/README.md)

### 411 · one 17.5 m trailer, eight lanes, and the bill that never adds up

`_411_TruckLoad` — one 17.5 m trailer, eight lanes, and the bill that never adds up.

[查看说明与截图](_411_TruckLoad/README.md)

### 412 · one same lot, cleared by normal inspection, rejected by tightened

`_412_AqlSample` — one same lot, cleared by normal inspection, rejected by tightened.

[查看说明与截图](_412_AqlSample/README.md)

### 413 · the greens are not over-ordered, the shelf life is too short

`_413_FreshReplenish` — the greens are not over-ordered, the shelf life is too short.

[查看说明与截图](_413_FreshReplenish/README.md)

### 414 · three days late is nothing, seventeen days late stops the line

`_414_SupplyChase` — three days late is nothing, seventeen days late stops the line.

[查看说明与截图](_414_SupplyChase/README.md)

### 415 · declared 2600 kW, pulled 3345 kW, the excess billed at double

`_415_PeakDemand` — declared 2600 kW, pulled 3345 kW, the excess billed at double.

[查看说明与截图](_415_PeakDemand/README.md)

### 416 · bolts and cable trays sharing one aisle, four hundred metres a day of walking between them

`_416_SlotAssign` — bolts and cable trays sharing one aisle, four hundred metres a day of walking between them.

[查看说明与截图](_416_SlotAssign/README.md)

### 417 · the loss is not in the volume, it is in the margin

`_417_PromoMix` — the loss is not in the volume, it is in the margin.

[查看说明与截图](_417_PromoMix/README.md)

### 418 · the nearest scrape and the burning car that is about to blow its service window cannot both be attended first

`_418_ClaimRoute` — the nearest scrape and the burning car that is about to blow its service window cannot both be attended first.

[查看说明与截图](_418_ClaimRoute/README.md)

### 419 · a fully released schedule still leaves empty chairs

`_419_NoShowSeat` — a fully released schedule still leaves empty chairs.

[查看说明与截图](_419_NoShowSeat/README.md)

### 420 · king rooms oversold by five, accessible rooms sitting empty

`_420_HotelYield` — king rooms oversold by five, accessible rooms sitting empty.

[查看说明与截图](_420_HotelYield/README.md)

### 421 · twenty-four swatches cut into 864 fields of view

`_421_FabricInspect` — twenty-four swatches cut into 864 fields of view.

[查看说明与截图](_421_FabricInspect/README.md)

### 422 · twenty-five rusted steel samples cut into 900 fields of view

`_422_SteelRust` — twenty-five rusted steel samples cut into 900 fields of view.

[查看说明与截图](_422_SteelRust/README.md)

### 423 · twenty-five steel samples cut into 900 fields of view, graded on the bright-spot channel

`_423_PlatePit` — twenty-five steel samples cut into 900 fields of view, graded on the bright-spot channel. The console's own finding is that the cue does not work, and the page says so in the header line.

[查看说明与截图](_423_PlatePit/README.md)

### 424 · track-bed inspection: six site photographs sliced into thirty inspection bands, three grading routes over the same bands, and a ledger that turns each band into money

`_424_Ballast` — track-bed inspection: six site photographs sliced into thirty inspection bands, three grading routes over the same bands, and a ledger that turns each band into money.

[查看说明与截图](_424_Ballast/README.md)

### 425 · tyre tread inspection: six photographs of real treads (fresh, block pattern, a depth gauge, fine wear, ageing cracks, near slick) sliced into thirty inspection bands, three grading routes over the same bands, and a ledger that turns each band into money

`_425_Tread` — tyre tread inspection: six photographs of real treads (fresh, block pattern, a depth gauge, fine wear, ageing cracks, near slick) sliced into thirty inspection bands, three grading routes over the same bands, and a ledger that turns each band into money.

[查看说明与截图](_425_Tread/README.md)

### 426 · road line marking inspection: six photographs of real carriageway lines (fresh paint, a clean line, after rain, a street line, faded yellow, a missing line) sliced into thirty inspection bands, three grading routes over the same bands, and a ledger that turns each band into money

`_426_Marking` — road line marking inspection: six photographs of real carriageway lines (fresh paint, a clean line, after rain, a street line, faded yellow, a missing line) sliced into thirty inspection bands, three grading routes over the same bands, and a ledger that turns each band into money.

[查看说明与截图](_426_Marking/README.md)

### 427 · turbine blade inspection: six photographs of real blades (a new blade, light erosion, an edge notch, coating spall, dust build-up, severe erosion) sliced into thirty inspection bands, three grading routes over the same bands, and a ledger that turns each band into money

`_427_Blade` — turbine blade inspection: six photographs of real blades (a new blade, light erosion, an edge notch, coating spall, dust build-up, severe erosion) sliced into thirty inspection bands, three grading routes over the same bands, and a ledger that turns each band into money.

[查看说明与截图](_427_Blade/README.md)

### 428 · blade remaining-life console

`_428_Blade` — blade remaining-life console. Eight blades are pulled through a 180 day horizon by three picking rules; whichever blade is still standing when it expires has to come off the tower early. Every number comes from the run itself, not from the deck.

[查看说明与截图](_428_Blade/README.md)

### 428 · moulded rubber part inspection: six photographs of real parts (a new face, light crazing, age hardening, oil fouling, a cut, delamination) sliced into thirty inspection bands, three grading routes over the same bands, and a ledger that turns each band into money

`_428_Rubber` — moulded rubber part inspection: six photographs of real parts (a new face, light crazing, age hardening, oil fouling, a cut, delamination) sliced into thirty inspection bands, three grading routes over the same bands, and a ledger that turns each band into money.

[查看说明与截图](_428_Rubber/README.md)

### 429 · grain silo surface inspection: six photographs of real grain beds (fresh grain, light mould spots, caking, insect damage, a heat-discoloured patch, heavy mould) sliced into thirty inspection bands, three grading routes over the same bands, and a ledger that turns each band into money

`_429_GrainMold` — grain silo surface inspection: six photographs of real grain beds (fresh grain, light mould spots, caking, insect damage, a heat-discoloured patch, heavy mould) sliced into thirty inspection bands, three grading routes over the same bands, and a ledger that turns each band into money.

[查看说明与截图](_429_GrainMold/README.md)

### 430 · condenser fin inspection: six photographs of real fin packs (clean fins, light dust, medium dust, catkin blockage, oil fouling, badly caked) sliced into thirty inspection bands, three grading routes over the same bands, and a ledger that turns each band into money

`_430_FinDust` — condenser fin inspection: six photographs of real fin packs (clean fins, light dust, medium dust, catkin blockage, oil fouling, badly caked) sliced into thirty inspection bands, three grading routes over the same bands, and a ledger that turns each band into money.

[查看说明与截图](_430_FinDust/README.md)

### 431 · masonry efflorescence inspection: six photographs of real walls (new wall, light bloom, white frost, blistering, powdering, heavy salt deposit) sliced into thirty inspection bands, three grading routes over the same bands, and a ledger that turns each band into money

`_431_Efflor` — masonry efflorescence inspection: six photographs of real walls (new wall, light bloom, white frost, blistering, powdering, heavy salt deposit) sliced into thirty inspection bands, three grading routes over the same bands, and a ledger that turns each band into money.

[查看说明与截图](_431_Efflor/README.md)

### 432 · drug batch expiry console

`_432_Fefo` — drug batch expiry console. Nine batches are pulled through a 180 day horizon by three picking rules; whichever batch is still on the shelf when the clock runs out has to be written off. Every number comes from the run itself, not from the deck.

[查看说明与截图](_432_Fefo/README.md)

### 433 · work in progress pacing console

`_433_WipPace` — work in progress pacing console. Six assembly stations are pulled through a 180 day horizon by three release rules; whichever station is still loaded when the line is due has to be expedited. Every number comes from the run itself, not from the deck.

[查看说明与截图](_433_WipPace/README.md)

### 434 · container yard rehandle console

`_434_YardShuffle` — container yard rehandle console. Eight stack lanes are pulled through a 180 day horizon by three stacking rules; whichever lane is still buried when the truck arrives has to be rehandled. Every number comes from the run itself, not from the deck.

[查看说明与截图](_434_YardShuffle/README.md)

### 435 · ten sheet photographs cut into 360 fields of view and read through three quarter-point routes

`_435_SheetScratch` — ten sheet photographs cut into 360 fields of view and read through three quarter-point routes.

[查看说明与截图](_435_SheetScratch/README.md)

### 436 · ten leather hide photographs cut into 360 fields of view and read through three quarter-point routes

`_436_LeatherHide` — ten leather hide photographs cut into 360 fields of view and read through three quarter-point routes.

[查看说明与截图](_436_LeatherHide/README.md)

### 437 · twelve timber and plywood boards cut into 432 fields of view and read through three quarter-point routes

`_437_WoodKnot` — twelve timber and plywood boards cut into 432 fields of view and read through three quarter-point routes.

[查看说明与截图](_437_WoodKnot/README.md)

### 438 · nine glazed tile faces cut into 324 fields of view and read through three quarter-point routes

`_438_TileGlaze` — nine glazed tile faces cut into 324 fields of view and read through three quarter-point routes.

[查看说明与截图](_438_TileGlaze/README.md)

### 439 · six marble slabs cut into 216 fields of view and read through three quarter-point routes

`_439_MarbleSlab` — six marble slabs cut into 216 fields of view and read through three quarter-point routes.

[查看说明与截图](_439_MarbleSlab/README.md)

### 440 · eleven denim lengths cut into 396 fields of view and read through eight quarter-point routes

`_440_DenimWeave` — eleven denim lengths cut into 396 fields of view and read through eight quarter-point routes.

[查看说明与截图](_440_DenimWeave/README.md)

### 441 · nine precast panels cut into 324 fields of view and read through seven quarter-point routes

`_441_Concrete` — nine precast panels cut into 324 fields of view and read through seven quarter-point routes.

[查看说明与截图](_441_Concrete/README.md)

### 442 · six brushed panels cut into 216 fields of view and read through eight quarter-point routes

`_442_BrushedSteel` — six brushed panels cut into 216 fields of view and read through eight quarter-point routes.

[查看说明与截图](_442_BrushedSteel/README.md)

### 443 · eight solar cells cut into 288 fields of view and read through seven quarter-point routes

`_443_SolarCell` — eight solar cells cut into 288 fields of view and read through seven quarter-point routes.

[查看说明与截图](_443_SolarCell/README.md)

### 444 · six weld beads cut into 216 fields of view and read through seven quarter-point routes

`_444_WeldBead` — six weld beads cut into 216 fields of view and read through seven quarter-point routes.

[查看说明与截图](_444_WeldBead/README.md)

### 445 · six glazed tile faces cut into 216 fields of view and read through eight quarter-point routes

`_445_TileGlaze` — six glazed tile faces cut into 216 fields of view and read through eight quarter-point routes.

[查看说明与截图](_445_TileGlaze/README.md)

### 446 · six marble slabs cut into 216 fields of view and read through seven quarter-point routes

`_446_MarbleSlab` — six marble slabs cut into 216 fields of view and read through seven quarter-point routes.

[查看说明与截图](_446_MarbleSlab/README.md)

### 447 · six leather hides cut into 216 fields of view and read through seven quarter-point routes

`_447_LeatherHide` — six leather hides cut into 216 fields of view and read through seven quarter-point routes.

[查看说明与截图](_447_LeatherHide/README.md)

### 448 · six timber boards cut into 216 fields of view and read through eight quarter-point routes

`_448_WoodKnot` — six timber boards cut into 216 fields of view and read through eight quarter-point routes.

[查看说明与截图](_448_WoodKnot/README.md)

### 449 · six tyre treads cut into 216 fields of view and read through seven quarter-point routes

`_449_Tread` — six tyre treads cut into 216 fields of view and read through seven quarter-point routes.

[查看说明与截图](_449_Tread/README.md)

### 450 · eight car paint panels cut into 288 fields of view and read through eight quarter-point routes

`_450_PaintOrange` — eight car paint panels cut into 288 fields of view and read through eight quarter-point routes.

[查看说明与截图](_450_PaintOrange/README.md)

### 451 · six corrugated sheets cut into 216 fields of view and read through seven quarter-point routes

`_451_Corrugated` — six corrugated sheets cut into 216 fields of view and read through seven quarter-point routes.

[查看说明与截图](_451_Corrugated/README.md)

### 452 · six blade sections cut into 216 fields of view and read through eight quarter-point routes

`_452_BladeErosion` — six blade sections cut into 216 fields of view and read through eight quarter-point routes.

[查看说明与截图](_452_BladeErosion/README.md)

### 453 · six runway sections cut into 216 fields of view and read through seven quarter-point routes

`_453_RunwayRubber` — six runway sections cut into 216 fields of view and read through seven quarter-point routes.

[查看说明与截图](_453_RunwayRubber/README.md)

### 454 · six carpet faces cut into 216 fields of view and read through seven quarter-point routes

`_454_RugStain` — six carpet faces cut into 216 fields of view and read through seven quarter-point routes.

[查看说明与截图](_454_RugStain/README.md)

### 460 · the window. Layout in _460_WeaveForm.lfm; this unit paints the two cards

`_460_WeaveEnd` — the window. Layout in _460_WeaveForm.lfm; this unit paints the two cards.

[查看说明与截图](_460_WeaveEnd/README.md)

### 461 · which guide roller printed the marks on the web

`_461_RollMark` — which guide roller printed the marks on the web. Ported verbatim from `<demos>`\Industry_Demo\_461_RollMark\_461_RollScene.pas (VCL); nothing in here was tied to VCL, so only the uses clause changed: IndustryDemo.Files was carried but never called, and it is dropped here.

[查看说明与截图](_461_RollMark/README.md)

### 462 · the window. Layout in _462_GearForm.lfm; this unit paints the two cards

`_462_GearContact` — the window. Layout in _462_GearForm.lfm; this unit paints the two cards.

[查看说明与截图](_462_GearContact/README.md)

### 463 · cloth surface defects: fifty trade names, eight physical quantities, one photograph, six pages

`_463_FabricDefect` — cloth surface defects: fifty trade names, eight physical quantities, one photograph, six pages.

[查看说明与截图](_463_FabricDefect/README.md)

### 464 · what a cloth inspection line costs per pixel, and what this machine can keep up with

`_464_LineRate` — what a cloth inspection line costs per pixel, and what this machine can keep up with.

[查看说明与截图](_464_LineRate/README.md)

### 465 · two tier fabric inspection: cheap full width discovery, then the 464 nine stage measurement only inside the boxes discovery hands over

`_465_Fast` — two tier fabric inspection: cheap full width discovery, then the 464 nine stage measurement only inside the boxes discovery hands over.

[查看说明与截图](_465_Fast/README.md)

### 469 · four colour offset register

`_469_PrintRegister` — One press run: 24 sheets, four plates (C M Y K). K is the reference plate, so every C/M/Y mark is read against the K cross at the same sheet position. What the demo is about is the difference between "the average offset is small" and "the plate is stable": a plate can sit close to zero and still keep walking, and a plate can keep walking and still pass a single sheet.

[查看说明与截图](_469_PrintRegister/README.md)

### 470 · overhead line sag and clearance

`_470_CableSag` — overhead line sag and clearance.

[查看说明与截图](_470_CableSag/README.md)

### 471 · one bolt, three criteria

`_471_TorqueAudit` — A flange joint is tightened to 120 Nm with the torque-angle method. The torque alone is not enough: a bolt that was hit twice reaches the number with almost no angle, and a bolt that relaxed after tightening still reads right on the wrench. So every bolt is judged on peak torque, the angle turned after the snug point, and the residual torque 24 h later.

[查看说明与截图](_471_TorqueAudit/README.md)

### 472 · aluminium foil pinholes under back light

`_472_Pinhole` — aluminium foil pinholes under back light.

[查看说明与截图](_472_Pinhole/README.md)

### 473 · SMT solder joint AOI: a board of 96 pads, eight planted defects, and the four measurements that separate a cold joint from a good one

`_473_SolderAOI` — SMT solder joint AOI: a board of 96 pads, eight planted defects, and the four measurements that separate a cold joint from a good one.

[查看说明与截图](_473_SolderAOI/README.md)

### 474 · flank wear of a turning insert, measured the way a tool-room does it

`_474_ToolWear` — flank wear of a turning insert, measured the way a tool-room does it.

[查看说明与截图](_474_ToolWear/README.md)

### 475 · cold-rolled strip: a surface inspection that is a tree, not a threshold

`_475_SteelGrade` — cold-rolled strip: a surface inspection that is a tree, not a threshold.

[查看说明与截图](_475_SteelGrade/README.md)

### 476 · a vial light-inspection machine, drawn as the tree it really is

`_476_VialInspect` — a vial light-inspection machine, drawn as the tree it really is.

[查看说明与截图](_476_VialInspect/README.md)

### 477 · plated through-hole (PTH) inspection, the way a fab actually argues about it: one board, six holes, four views of each hole, and the hard part is not the threshold, it is putting four views back onto the same hole

`_477_PthInspect` — plated through-hole (PTH) inspection, the way a fab actually argues about it: one board, six holes, four views of each hole, and the hard part is not the threshold, it is putting four views back onto the same hole.

[查看说明与截图](_477_PthInspect/README.md)

### 478 · radiographic inspection of a casting, the way a foundry actually argues about it: one film, a wall that is three different thicknesses, and a defect that is invisible not because the algorithm is bad but because the contrast is below the noise of the film

`_478_XrayCast` — radiographic inspection of a casting, the way a foundry actually argues about it: one film, a wall that is three different thicknesses, and a defect that is invisible not because the algorithm is bad but because the contrast is below the noise of the film.

[查看说明与截图](_478_XrayCast/README.md)

### 479 · a coated optic under two dark-field lamps, graded the way the spec sheet actually grades it: a scratch number and a dig number, two different limits for the clear aperture and for the rim, and a total length budget per zone

`_479_ScratchDig` — a coated optic under two dark-field lamps, graded the way the spec sheet actually grades it: a scratch number and a dig number, two different limits for the clear aperture and for the rim, and a total length budget per zone.

[查看说明与截图](_479_ScratchDig/README.md)

### 480 · the same lens photographed twice, before and after coating, and the question is not "what grade is it" but "is it still the same part"

`_480_CoatShift` — the same lens photographed twice, before and after coating, and the question is not "what grade is it" but "is it still the same part".

[查看说明与截图](_480_CoatShift/README.md)

### 481 · a lot, not a part

`_481_BatchDrift` — 480 judged one lens twice: same object, two shots, is it still the same place. 481 goes one step out: twenty four parts off one line, one fixture, one exposure. Nothing moves much and nobody is comparing two photographs of the same thing - which is exactly why the question changes.

[查看说明与截图](_481_BatchDrift/README.md)

### 482 · two stations, one lot, and the question nobody asks out loud

`_482_StationAgree` — two stations, one lot, and the question nobody asks out loud.

[查看说明与截图](_482_StationAgree/README.md)

### 483 · one part, three numbers, and a record that kept one of them

`_483_ArchivePick` — one part, three numbers, and a record that kept one of them.

[查看说明与截图](_483_ArchivePick/README.md)

### 484 · five parts were never measured, and the record says they passed

`_484_NullPass` — five parts were never measured, and the record says they passed.

[查看说明与截图](_484_NullPass/README.md)

### 485 · the operator adjusts on every piece, and the process gets worse

`_485_Tamper` — the operator adjusts on every piece, and the process gets worse.

[查看说明与截图](_485_Tamper/README.md)

### 486 · the part is checked, rejected, checked again, and shipped

`_486_Recheck` — the part is checked, rejected, checked again, and shipped.

[查看说明与截图](_486_Recheck/README.md)

### 487 · the report says Cpk 1.67, the customer sends the parts back

`_487_CpkGap` — the report says Cpk 1.67, the customer sends the parts back.

[查看说明与截图](_487_CpkGap/README.md)

### 488 · the same 2400 pieces, two sampler forms, two capability numbers

`_488_Window` — the same 2400 pieces, two sampler forms, two capability numbers.

[查看说明与截图](_488_Window/README.md)

### 489 · three parts, each in tolerance, and one stack that will not fit

`_489_TolStack` — three parts, each in tolerance, and one stack that will not fit.

[查看说明与截图](_489_TolStack/README.md)
