{ -----------------------------------------------------------------------------
  Z.Geometry.RectPacking.inc
  -----------------------------------------------------------------------------
  rsOptimized implementation for TRectPacking.

  Algorithm
  ---------
  MaxRects (Jukka Jylanki, "A Thousand Ways to Pack the Bin").
  The packer maintains a list of maximal free rectangles. Every item is
  inserted into the free rectangle that scores best under one of four
  placement heuristics:
    0 = Best Short Side Fit  (BSSF)
    1 = Best Long Side Fit   (BLSF)
    2 = Best Area Fit        (BAF)
    3 = Bottom Left          (BL)

  No single heuristic is universally best, therefore a bounded multi-start
  search is performed over:
    * five deterministic item orders (area, longest side, height, width,
      perimeter, all descending with item index as final tie breaker),
    * the four heuristics above,
    * a geometric sequence of container widths (auto-size mode only).

  The layout objective is:
    * rpoAuto (default): reject layouts longer than 2:1 or taller than 1:2;
      among the remaining candidates prefer the area tolerance, then the
      smallest longest side.  If the area tolerance contains no such shape,
      the smallest area inside the aspect guard wins.  This prevents one-row
      results when the item count factors badly (e.g. 13 equal squares).
    * rpoLandscape/rpoPortrait/rpoSquare: prefer the requested aspect; if no
      visually acceptable candidate exists inside the area tolerance, shape
      wins over the tolerance.
  In fixed container mode the number of packed items is the primary criterion
  and the used area is the secondary one.

  Margin semantics (rsOptimized only)
  -----------------------------------
  Every item reserves a cell of (Width + 2*Margins) x (Height + 2*Margins)
  and is placed at (Cell.Left + Margins, Cell.Top + Margins).  Spacing is
  therefore symmetric on all four sides.  MaxWidth/MaxHeight report the
  bounds of the used cells, which include the outer margins.

  Guarantees
  ----------
  * The item list order, item IDs and user data are never changed.
  * Auto-size mode always packs every item; a deterministic shelf packer is
    used as a fallback if MaxRects cannot place an item (should not happen).
  * Fixed-size mode marks items that do not fit with error = True and leaves
    their Rect untouched.
  * No randomness: identical input always produces identical output.
  ----------------------------------------------------------------------------- }

type
  TRectPackOpt_Item = record
    W, H: TGeoFloat;    // Padded cell size (original size + 2 * Margins).
    OW, OH: TGeoFloat;  // Original item size.
  end;

  TRectPackOpt_Items = array of TRectPackOpt_Item;
  TRectPackOpt_Ints = array of TGeoInt;
  TRectPackOpt_Floats = array of TGeoFloat;
  TRectPackOpt_Rects = array of TRectV2;

  TRectPackOpt_Placement = record
    Cell: TRectV2;
    Placed: Boolean;
  end;

  TRectPackOpt_Placements = array of TRectPackOpt_Placement;

  TRectPackOpt_Trial = record
    OrderKind: TGeoInt;
    Heuristic: TGeoInt;
  end;

  TRectPackOpt_Trials = array of TRectPackOpt_Trial;

  { Metrics of one successful auto-size trial.  Only metrics are retained;
    the selected trial is packed once more at the end to obtain placements. }
  TRectPackOpt_Candidate = record
    Area: TGeoFloat;
    W, H: TGeoFloat;
    MaxSide: TGeoFloat;
    ContainerW: TGeoFloat;
    WidthIndex: TGeoInt;  // index into Widths_, -1 for a refined width
    Trial: TGeoInt;
  end;

  TRectPackOpt_Candidates = array of TRectPackOpt_Candidate;

const
  RectPackOpt_Epsilon = 1.0E-4;
  RectPackOpt_MaxFloat = 3.402823E+38;
  { Auto-size never accepts a layout longer than 2:1 (or taller than 1:2)
    merely because it has a smaller area.  This prevents the one-row/one-column
    degenerate result when the item count factors badly (e.g. 13 equal squares).
    Explicit rpoLandscape/rpoPortrait/rpoSquare are not affected by this guard. }
  RectPackOpt_Auto_Max_Aspect = 2.0;
  { An explicit orientation is considered visually acceptable when its aspect
    is within exp(0.35) ~= 1.42x of the requested target.  If no candidate
    meets this inside the area tolerance, shape wins over the area tolerance. }
  RectPackOpt_Shape_Score_Limit = 0.35;

function RectPackOpt_Intersects(const A_, B_: TRectV2): Boolean;
begin
  Result := (A_[0, 0] < B_[1, 0] - RectPackOpt_Epsilon) and
            (B_[0, 0] < A_[1, 0] - RectPackOpt_Epsilon) and
            (A_[0, 1] < B_[1, 1] - RectPackOpt_Epsilon) and
            (B_[0, 1] < A_[1, 1] - RectPackOpt_Epsilon);
end;

procedure RectPackOpt_SplitFree(var Free_: TRectPackOpt_Rects; const Used_: TRectV2);
var
  New_: TRectPackOpt_Rects;
  New_N_, I_: TGeoInt;
  F_: TRectV2;

  procedure Push(const R_: TRectV2);
  begin
    if (RectWidth(R_) <= RectPackOpt_Epsilon) or
       (RectHeight(R_) <= RectPackOpt_Epsilon) then
        Exit;
    if New_N_ >= Length(New_) then
        SetLength(New_, Length(New_) * 2 + 8);
    New_[New_N_] := R_;
    Inc(New_N_);
  end;

begin
  // Maximal free rectangles are pairwise disjoint by construction, therefore
  // the slices produced from one free rectangle can never be contained in a
  // different surviving free rectangle.  A plain append is sufficient and
  // avoids the usual O(n^2) containment prune.
  SetLength(New_, Length(Free_) + 4);
  New_N_ := 0;

  for I_ := 0 to High(Free_) do
    begin
      F_ := Free_[I_];
      if not RectPackOpt_Intersects(F_, Used_) then
          Push(F_)
      else
        begin
          // Slice above the used rectangle.
          if (Used_[0, 1] > F_[0, 1]) and (Used_[0, 1] < F_[1, 1]) then
              Push(RectV2(F_[0, 0], F_[0, 1], F_[1, 0], Used_[0, 1]));
          // Slice below the used rectangle.
          if (Used_[1, 1] < F_[1, 1]) and (Used_[1, 1] > F_[0, 1]) then
              Push(RectV2(F_[0, 0], Used_[1, 1], F_[1, 0], F_[1, 1]));
          // Slice to the left of the used rectangle.
          if (Used_[0, 0] > F_[0, 0]) and (Used_[0, 0] < F_[1, 0]) then
              Push(RectV2(F_[0, 0], MaxF(F_[0, 1], Used_[0, 1]),
                          Used_[0, 0], MinF(F_[1, 1], Used_[1, 1])));
          // Slice to the right of the used rectangle.
          if (Used_[1, 0] < F_[1, 0]) and (Used_[1, 0] > F_[0, 0]) then
              Push(RectV2(Used_[1, 0], MaxF(F_[0, 1], Used_[0, 1]),
                          F_[1, 0], MinF(F_[1, 1], Used_[1, 1])));
        end;
    end;

  SetLength(New_, New_N_);
  Free_ := New_;
end;

function RectPackOpt_Eval(const F_: TRectV2; W_, H_: TGeoFloat;
  Heuristic_: TGeoInt; out ScoreA_, ScoreB_: TGeoFloat): Boolean;
var
  Left_W_, Left_H_, Short_Side_, Long_Side_, Area_Fit_: TGeoFloat;
begin
  Left_W_ := RectWidth(F_) - W_;
  Left_H_ := RectHeight(F_) - H_;
  Result := (Left_W_ >= 0) and (Left_H_ >= 0);
  if not Result then
    begin
      ScoreA_ := RectPackOpt_MaxFloat;
      ScoreB_ := RectPackOpt_MaxFloat;
      Exit;
    end;

  Short_Side_ := MinF(Left_W_, Left_H_);
  Long_Side_ := MaxF(Left_W_, Left_H_);

  case Heuristic_ of
    1: // Best Long Side Fit.
      begin
        ScoreA_ := Long_Side_;
        ScoreB_ := Short_Side_;
      end;
    2: // Best Area Fit.
      begin
        Area_Fit_ := RectArea(F_) - W_ * H_;
        ScoreA_ := Area_Fit_;
        ScoreB_ := Short_Side_;
      end;
    3: // Bottom Left: lowest top edge first, then leftmost.
      begin
        ScoreA_ := F_[0, 1] + H_;
        ScoreB_ := F_[0, 0];
      end;
    else // Best Short Side Fit.
      begin
        ScoreA_ := Short_Side_;
        ScoreB_ := Long_Side_;
      end;
  end;
end;

function RectPackOpt_CompareOrder(const Items_: TRectPackOpt_Items;
  I1_, I2_, Kind_: TGeoInt): TGeoInt;
var
  A1_, A2_: TGeoFloat;
begin
  case Kind_ of
    1: // Longest side, descending.
      begin
        A1_ := MaxF(Items_[I1_].W, Items_[I1_].H);
        A2_ := MaxF(Items_[I2_].W, Items_[I2_].H);
      end;
    2: // Height, descending.
      begin
        A1_ := Items_[I1_].H;
        A2_ := Items_[I2_].H;
      end;
    3: // Width, descending.
      begin
        A1_ := Items_[I1_].W;
        A2_ := Items_[I2_].W;
      end;
    4: // Perimeter, descending.
      begin
        A1_ := Items_[I1_].W + Items_[I1_].H;
        A2_ := Items_[I2_].W + Items_[I2_].H;
      end;
    else // Area, descending.
      begin
        A1_ := Items_[I1_].W * Items_[I1_].H;
        A2_ := Items_[I2_].W * Items_[I2_].H;
      end;
  end;

  if A1_ > A2_ + RectPackOpt_Epsilon then
      Result := -1
  else if A1_ < A2_ - RectPackOpt_Epsilon then
      Result := 1
  else if I1_ < I2_ then
      Result := -1
  else if I1_ > I2_ then
      Result := 1
  else
      Result := 0;
end;

procedure RectPackOpt_SortOrder(var Order_: TRectPackOpt_Ints;
  const Items_: TRectPackOpt_Items; Kind_: TGeoInt);
var
  Src_, Dst_, Swap_: TRectPackOpt_Ints;
  N_, Span_, I_, Lo_, Mid_, Hi_, P_, Q_, K_: TGeoInt;
begin
  N_ := Length(Order_);
  if N_ < 2 then
      Exit;

  SetLength(Src_, N_);
  SetLength(Dst_, N_);
  for I_ := 0 to N_ - 1 do
      Src_[I_] := Order_[I_];

  Span_ := 1;
  while Span_ < N_ do
    begin
      I_ := 0;
      while I_ < N_ do
        begin
          Lo_ := I_;
          Mid_ := I_ + Span_;
          if Mid_ > N_ then
              Mid_ := N_;
          Hi_ := Mid_ + Span_;
          if Hi_ > N_ then
              Hi_ := N_;

          P_ := Lo_;
          Q_ := Mid_;
          K_ := Lo_;
          while (P_ < Mid_) and (Q_ < Hi_) do
            begin
              if RectPackOpt_CompareOrder(Items_, Src_[P_], Src_[Q_], Kind_) <= 0 then
                begin
                  Dst_[K_] := Src_[P_];
                  Inc(P_);
                end
              else
                begin
                  Dst_[K_] := Src_[Q_];
                  Inc(Q_);
                end;
              Inc(K_);
            end;
          while P_ < Mid_ do
            begin
              Dst_[K_] := Src_[P_];
              Inc(P_);
              Inc(K_);
            end;
          while Q_ < Hi_ do
            begin
              Dst_[K_] := Src_[Q_];
              Inc(Q_);
              Inc(K_);
            end;

          I_ := Hi_;
        end;

      Swap_ := Src_;
      Src_ := Dst_;
      Dst_ := Swap_;
      Span_ := Span_ * 2;
    end;

  for I_ := 0 to N_ - 1 do
      Order_[I_] := Src_[I_];
end;

function RectPackOpt_Pack(const Items_: TRectPackOpt_Items;
  const Order_: TRectPackOpt_Ints; Heuristic_: TGeoInt;
  Container_W_, Container_H_: TGeoFloat; Allow_Partial_: Boolean;
  var Placements_: TRectPackOpt_Placements): TGeoInt;
var
  Free_: TRectPackOpt_Rects;
  I_, K_, Idx_, Best_: TGeoInt;
  W_, H_, Best_A_, Best_B_, Score_A_, Score_B_: TGeoFloat;
  Cell_: TRectV2;
  Improved_: Boolean;
begin
  SetLength(Placements_, Length(Items_));
  for I_ := 0 to High(Placements_) do
    begin
      Placements_[I_].Cell := RectV2(0, 0, 0, 0);
      Placements_[I_].Placed := False;
    end;

  SetLength(Free_, 1);
  Free_[0] := RectV2(0, 0, Container_W_, Container_H_);
  Result := 0;

  for K_ := 0 to High(Order_) do
    begin
      Idx_ := Order_[K_];
      W_ := Items_[Idx_].W;
      H_ := Items_[Idx_].H;

      Best_ := -1;
      Best_A_ := RectPackOpt_MaxFloat;
      Best_B_ := RectPackOpt_MaxFloat;

      for I_ := 0 to High(Free_) do
        begin
          if not RectPackOpt_Eval(Free_[I_], W_, H_, Heuristic_, Score_A_, Score_B_) then
              Continue;

          Improved_ := False;
          if Best_ < 0 then
              Improved_ := True
          else if Score_A_ < Best_A_ - RectPackOpt_Epsilon then
              Improved_ := True
          else if (Score_A_ <= Best_A_ + RectPackOpt_Epsilon) and
                  (Score_B_ < Best_B_ - RectPackOpt_Epsilon) then
              Improved_ := True
          else if (Score_A_ <= Best_A_ + RectPackOpt_Epsilon) and
                  (Score_B_ <= Best_B_ + RectPackOpt_Epsilon) then
            begin
              if Free_[I_][0, 1] < Free_[Best_][0, 1] - RectPackOpt_Epsilon then
                  Improved_ := True
              else if (Free_[I_][0, 1] <= Free_[Best_][0, 1] + RectPackOpt_Epsilon) and
                      (Free_[I_][0, 0] < Free_[Best_][0, 0] - RectPackOpt_Epsilon) then
                  Improved_ := True;
            end;

          if Improved_ then
            begin
              Best_ := I_;
              Best_A_ := Score_A_;
              Best_B_ := Score_B_;
            end;
        end;

      if Best_ < 0 then
        begin
          if Allow_Partial_ then
              Continue
          else
              Exit;
        end;

      Cell_ := RectV2(Free_[Best_][0, 0], Free_[Best_][0, 1],
                      Free_[Best_][0, 0] + W_, Free_[Best_][0, 1] + H_);
      Placements_[Idx_].Cell := Cell_;
      Placements_[Idx_].Placed := True;
      Inc(Result);
      RectPackOpt_SplitFree(Free_, Cell_);
    end;
end;

function RectPackOpt_PackShelf(const Items_: TRectPackOpt_Items;
  const Order_: TRectPackOpt_Ints; Container_W_: TGeoFloat;
  var Placements_: TRectPackOpt_Placements): TGeoInt;
var
  I_, Idx_: TGeoInt;
  X_, Y_, Row_H_, W_, H_: TGeoFloat;
  Cell_: TRectV2;
begin
  SetLength(Placements_, Length(Items_));
  for I_ := 0 to High(Placements_) do
    begin
      Placements_[I_].Cell := RectV2(0, 0, 0, 0);
      Placements_[I_].Placed := False;
    end;

  Result := 0;
  X_ := 0;
  Y_ := 0;
  Row_H_ := 0;

  for I_ := 0 to High(Order_) do
    begin
      Idx_ := Order_[I_];
      W_ := Items_[Idx_].W;
      H_ := Items_[Idx_].H;

      if (X_ + W_ > Container_W_ + RectPackOpt_Epsilon) and (X_ > 0) then
        begin
          X_ := 0;
          Y_ := Y_ + Row_H_;
          Row_H_ := 0;
        end;

      Cell_ := RectV2(X_, Y_, X_ + W_, Y_ + H_);
      Placements_[Idx_].Cell := Cell_;
      Placements_[Idx_].Placed := True;
      Inc(Result);

      X_ := X_ + W_;
      if H_ > Row_H_ then
          Row_H_ := H_;
    end;
end;

procedure RectPackOpt_UsedBounds(const Placements_: TRectPackOpt_Placements;
  out Used_W_, Used_H_: TGeoFloat);
var
  I_: TGeoInt;
begin
  Used_W_ := 0;
  Used_H_ := 0;
  for I_ := 0 to High(Placements_) do
    if Placements_[I_].Placed then
      begin
        Used_W_ := MaxF(Used_W_, Placements_[I_].Cell[1, 0]);
        Used_H_ := MaxF(Used_H_, Placements_[I_].Cell[1, 1]);
      end;
end;

procedure RectPackOpt_CopyPlacements(const Src_: TRectPackOpt_Placements;
  var Dst_: TRectPackOpt_Placements);
var
  I_: TGeoInt;
begin
  SetLength(Dst_, Length(Src_));
  for I_ := 0 to High(Src_) do
      Dst_[I_] := Src_[I_];
end;

function RectPackOpt_Min_Area(const C_: TRectPackOpt_Candidates): TGeoFloat;
var
  I_: TGeoInt;
begin
  Result := RectPackOpt_MaxFloat;
  for I_ := 0 to High(C_) do
    if C_[I_].Area < Result then
        Result := C_[I_].Area;
end;

{ Pure area-first selection.  Used as a defensive fallback by the compact
  selector, and kept because its ordering is deterministic and stable. }
function RectPackOpt_Select_Auto(const C_: TRectPackOpt_Candidates): TGeoInt;
var
  I_: TGeoInt;
  Best_Area_, Best_Max_Side_, Best_H_: TGeoFloat;
begin
  Result := -1;
  Best_Area_ := RectPackOpt_MaxFloat;
  Best_Max_Side_ := RectPackOpt_MaxFloat;
  Best_H_ := RectPackOpt_MaxFloat;

  for I_ := 0 to High(C_) do
    begin
      if (Result < 0) or
         (C_[I_].Area < Best_Area_ - RectPackOpt_Epsilon) or
         ((C_[I_].Area <= Best_Area_ + RectPackOpt_Epsilon) and
          ((C_[I_].MaxSide < Best_Max_Side_ - RectPackOpt_Epsilon) or
           ((C_[I_].MaxSide <= Best_Max_Side_ + RectPackOpt_Epsilon) and
            (C_[I_].H < Best_H_ - RectPackOpt_Epsilon)))) then
        begin
          Result := I_;
          Best_Area_ := C_[I_].Area;
          Best_Max_Side_ := C_[I_].MaxSide;
          Best_H_ := C_[I_].H;
        end;
    end;
end;

function RectPackOpt_Aspect_OK(W_, H_: TGeoFloat; Max_Aspect_: TGeoFloat): Boolean;
begin
  if Max_Aspect_ <= RectPackOpt_Epsilon then
      Max_Aspect_ := RectPackOpt_Auto_Max_Aspect;
  Result := (W_ <= H_ * Max_Aspect_ + RectPackOpt_Epsilon) and
            (H_ <= W_ * Max_Aspect_ + RectPackOpt_Epsilon);
end;

{ Choose a usable auto-size layout in two stages:
    0 - candidates inside the area tolerance and inside the 2:1 aspect guard;
        choose the smallest longest side (most compact);
    1 - if the tolerance is too tight to contain such a layout, ignore the
        tolerance but keep the aspect guard and choose the smallest area.
  The second stage is what prevents a one-row layout from winning when the
  item count factors badly (13 equal squares, for example).  If no candidate
  passes the aspect guard, fall back to the pure area-first selection. }
function RectPackOpt_Select_Shaped(const C_: TRectPackOpt_Candidates;
  Tolerance_: TGeoFloat): TGeoInt;
var
  I_, Pass_: TGeoInt;
  Min_Area_, Limit_, Best_Max_Side_, Best_Area_, Best_H_: TGeoFloat;
begin
  Result := -1;
  if Length(C_) = 0 then
      Exit;

  if Tolerance_ < 0 then
      Tolerance_ := 0;
  if Tolerance_ > 0.5 then
      Tolerance_ := 0.5;

  Min_Area_ := RectPackOpt_Min_Area(C_);
  Limit_ := Min_Area_ * (1.0 + Tolerance_);

  for Pass_ := 0 to 1 do
    begin
      Best_Max_Side_ := RectPackOpt_MaxFloat;
      Best_Area_ := RectPackOpt_MaxFloat;
      Best_H_ := RectPackOpt_MaxFloat;

      for I_ := 0 to High(C_) do
        begin
          if not RectPackOpt_Aspect_OK(C_[I_].W, C_[I_].H,
            RectPackOpt_Auto_Max_Aspect) then
              Continue;
          if (Pass_ = 0) and
             (C_[I_].Area > Limit_ + RectPackOpt_Epsilon) then
              Continue;

          if Pass_ = 0 then
            begin
              // Near-minimum area: prefer the most compact shape.
              if (Result < 0) or
                 (C_[I_].MaxSide < Best_Max_Side_ - RectPackOpt_Epsilon) or
                 ((C_[I_].MaxSide <= Best_Max_Side_ + RectPackOpt_Epsilon) and
                  ((C_[I_].Area < Best_Area_ - RectPackOpt_Epsilon) or
                   ((C_[I_].Area <= Best_Area_ + RectPackOpt_Epsilon) and
                    (C_[I_].H < Best_H_ - RectPackOpt_Epsilon)))) then
                begin
                  Result := I_;
                  Best_Max_Side_ := C_[I_].MaxSide;
                  Best_Area_ := C_[I_].Area;
                  Best_H_ := C_[I_].H;
                end;
            end
          else
            begin
              // Tolerance cannot be met: keep the shape guard and minimize
              // area, then longest side and height.
              if (Result < 0) or
                 (C_[I_].Area < Best_Area_ - RectPackOpt_Epsilon) or
                 ((C_[I_].Area <= Best_Area_ + RectPackOpt_Epsilon) and
                  ((C_[I_].MaxSide < Best_Max_Side_ - RectPackOpt_Epsilon) or
                   ((C_[I_].MaxSide <= Best_Max_Side_ + RectPackOpt_Epsilon) and
                    (C_[I_].H < Best_H_ - RectPackOpt_Epsilon)))) then
                begin
                  Result := I_;
                  Best_Max_Side_ := C_[I_].MaxSide;
                  Best_Area_ := C_[I_].Area;
                  Best_H_ := C_[I_].H;
                end;
            end;
        end;

      if Result >= 0 then
          Break;
    end;

  if Result < 0 then
      Result := RectPackOpt_Select_Auto(C_);
end;

function RectPackOpt_Orientation_Target(O_: TRectPacking_Orientation): TGeoFloat;
begin
  case O_ of
    rpoLandscape: Result := 4.0 / 3.0;
    rpoPortrait: Result := 3.0 / 4.0;
    rpoSquare: Result := 1.0;
  else
    Result := 0;
  end;
end;

function RectPackOpt_Orientation_OK(W_, H_: TGeoFloat;
  O_: TRectPacking_Orientation): Boolean;
begin
  case O_ of
    rpoLandscape:
      Result := W_ >= H_ - RectPackOpt_Epsilon;
    rpoPortrait:
      Result := H_ >= W_ - RectPackOpt_Epsilon;
  else
    Result := True;
  end;
end;

function RectPackOpt_Orientation_Score(W_, H_: TGeoFloat;
  O_: TRectPacking_Orientation): TGeoFloat;
var
  Ratio_, Target_: TGeoFloat;
begin
  if (W_ <= RectPackOpt_Epsilon) and (H_ <= RectPackOpt_Epsilon) then
      Exit(0);

  if H_ <= RectPackOpt_Epsilon then
      Ratio_ := RectPackOpt_MaxFloat
  else
      Ratio_ := W_ / H_;

  if Ratio_ <= RectPackOpt_Epsilon then
      Ratio_ := RectPackOpt_Epsilon;

  Target_ := RectPackOpt_Orientation_Target(O_);
  if Target_ <= RectPackOpt_Epsilon then
      Exit(0);

  Result := Abs(Ln(Ratio_ / Target_));
end;

{ Choose the candidate closest to the requested orientation.  Three passes:
    0 - correct orientation, inside the area tolerance, and visually acceptable
        (aspect within RectPackOpt_Shape_Score_Limit of the target);
    1 - correct orientation and visually acceptable, ignoring the area
        tolerance; shape wins over area when the tolerance is too tight;
    2 - any candidate (defensive fallback when no correct orientation exists).
  This prevents a one-row layout from being selected for rpoLandscape /
  rpoPortrait / rpoSquare simply because it is the only candidate inside a
  tight area tolerance. }
function RectPackOpt_Select_Oriented(const C_: TRectPackOpt_Candidates;
  O_: TRectPacking_Orientation; Tolerance_: TGeoFloat): TGeoInt;
var
  I_, Pass_: TGeoInt;
  Min_Area_, Limit_, Score_, Best_Score_: TGeoFloat;
  Best_Area_, Best_Max_Side_, Best_H_: TGeoFloat;
begin
  Result := -1;
  if Length(C_) = 0 then
      Exit;

  if Tolerance_ < 0 then
      Tolerance_ := 0;
  if Tolerance_ > 0.5 then
      Tolerance_ := 0.5;

  Min_Area_ := RectPackOpt_Min_Area(C_);
  Limit_ := Min_Area_ * (1.0 + Tolerance_);

  Best_Score_ := RectPackOpt_MaxFloat;
  Best_Area_ := RectPackOpt_MaxFloat;
  Best_Max_Side_ := RectPackOpt_MaxFloat;
  Best_H_ := RectPackOpt_MaxFloat;

  for Pass_ := 0 to 2 do
    begin
      for I_ := 0 to High(C_) do
        begin
          if Pass_ = 0 then
            begin
              if C_[I_].Area > Limit_ + RectPackOpt_Epsilon then
                  Continue;
              if not RectPackOpt_Orientation_OK(C_[I_].W, C_[I_].H, O_) then
                  Continue;
            end
          else if Pass_ = 1 then
            begin
              if not RectPackOpt_Orientation_OK(C_[I_].W, C_[I_].H, O_) then
                  Continue;
            end;

          Score_ := RectPackOpt_Orientation_Score(C_[I_].W, C_[I_].H, O_);
          if (Pass_ < 2) and (Score_ > RectPackOpt_Shape_Score_Limit) then
              Continue;

          if (Result < 0) or
             (Score_ < Best_Score_ - RectPackOpt_Epsilon) or
             ((Score_ <= Best_Score_ + RectPackOpt_Epsilon) and
              ((C_[I_].Area < Best_Area_ - RectPackOpt_Epsilon) or
               ((C_[I_].Area <= Best_Area_ + RectPackOpt_Epsilon) and
                ((C_[I_].MaxSide < Best_Max_Side_ - RectPackOpt_Epsilon) or
                 ((C_[I_].MaxSide <= Best_Max_Side_ + RectPackOpt_Epsilon) and
                  (C_[I_].H < Best_H_ - RectPackOpt_Epsilon)))))) then
            begin
              Result := I_;
              Best_Score_ := Score_;
              Best_Area_ := C_[I_].Area;
              Best_Max_Side_ := C_[I_].MaxSide;
              Best_H_ := C_[I_].H;
            end;
        end;

      if Result >= 0 then
          Break;
    end;
end;

procedure TRectPacking.Build_Optimized;
begin
  Build_Optimized(0, 0);
end;

procedure TRectPacking.Build_Optimized(SpaceWidth, SpaceHeight: TGeoFloat);
var
  N_, I_, K_, T_, W_Index_, W_Count_, Count_: TGeoInt;
  M_, Max_Cell_W_, Sum_Cell_W_, Sum_Cell_H_, Total_H_: TGeoFloat;
  Items_: TRectPackOpt_Items;
  Orders_: array [0 .. 4] of TRectPackOpt_Ints;
  Trials_: TRectPackOpt_Trials;
  Widths_: TRectPackOpt_Floats;
  Placements_, Best_Placements_, Source_: TRectPackOpt_Placements;
  Coarse_Candidates_, Candidates_: TRectPackOpt_Candidates;
  Center_Index_, Selected_Index_: TGeoInt;
  Used_W_, Used_H_, Used_Area_, Used_Max_Side_: TGeoFloat;
  Best_Area_, Best_Max_Side_, Best_Used_W_, Best_Used_H_: TGeoFloat;
  Best_Count_: TGeoInt;
  Has_Best_, Is_Fixed_: Boolean;
  W_Lo_, W_Hi_, Refine_W_: TGeoFloat;

  procedure Add_Candidate(Width_: TGeoFloat; Width_Index_, Trial_: TGeoInt);
  var
    W_, H_: TGeoFloat;
    C_: TRectPackOpt_Candidate;
  begin
    RectPackOpt_UsedBounds(Placements_, W_, H_);
    C_.Area := W_ * H_;
    C_.W := W_;
    C_.H := H_;
    C_.MaxSide := MaxF(W_, H_);
    C_.ContainerW := Width_;
    C_.WidthIndex := Width_Index_;
    C_.Trial := Trial_;
    SetLength(Candidates_, Length(Candidates_) + 1);
    Candidates_[High(Candidates_)] := C_;
  end;

begin
  N_ := FList.Count;
  if N_ = 0 then
    begin
      MaxWidth := 0;
      MaxHeight := 0;
      Exit;
    end;

  M_ := Margins;
  if M_ < 0 then
      M_ := 0;

  SetLength(Items_, N_);
  Max_Cell_W_ := 0;
  Sum_Cell_W_ := 0;
  Sum_Cell_H_ := 0;
  for I_ := 0 to N_ - 1 do
    begin
      Items_[I_].OW := RectWidth(FList[I_]^.Rect);
      Items_[I_].OH := RectHeight(FList[I_]^.Rect);
      Items_[I_].W := Items_[I_].OW + M_ * 2;
      Items_[I_].H := Items_[I_].OH + M_ * 2;
      Max_Cell_W_ := MaxF(Max_Cell_W_, Items_[I_].W);
      Sum_Cell_W_ := Sum_Cell_W_ + Items_[I_].W;
      Sum_Cell_H_ := Sum_Cell_H_ + Items_[I_].H;
    end;

  for K_ := 0 to 4 do
    begin
      SetLength(Orders_[K_], N_);
      for I_ := 0 to N_ - 1 do
          Orders_[K_][I_] := I_;
      RectPackOpt_SortOrder(Orders_[K_], Items_, K_);
    end;

  if N_ <= 300 then
    begin
      SetLength(Trials_, 20);
      T_ := 0;
      for K_ := 0 to 4 do
        for I_ := 0 to 3 do
          begin
            Trials_[T_].OrderKind := K_;
            Trials_[T_].Heuristic := I_;
            Inc(T_);
          end;
    end
  else if N_ <= 1200 then
    begin
      SetLength(Trials_, 16);
      T_ := 0;
      for K_ := 0 to 3 do
        for I_ := 0 to 3 do
          begin
            Trials_[T_].OrderKind := K_;
            Trials_[T_].Heuristic := I_;
            Inc(T_);
          end;
    end
  else
    begin
      SetLength(Trials_, 4);
      Trials_[0].OrderKind := 0;
      Trials_[0].Heuristic := 0;
      Trials_[1].OrderKind := 0;
      Trials_[1].Heuristic := 2;
      Trials_[2].OrderKind := 1;
      Trials_[2].Heuristic := 0;
      Trials_[3].OrderKind := 1;
      Trials_[3].Heuristic := 2;
    end;

  Has_Best_ := False;
  Best_Area_ := RectPackOpt_MaxFloat;
  Best_Max_Side_ := RectPackOpt_MaxFloat;
  Best_Used_W_ := 0;
  Best_Used_H_ := 0;
  Best_Count_ := -1;
  Best_Placements_ := nil;
  Candidates_ := nil;

  Is_Fixed_ := (SpaceWidth > 0) and (SpaceHeight > 0);

  if Is_Fixed_ then
    begin
      // Fixed container: prefer the largest number of packed items first,
      // then the smallest used area.
      for T_ := 0 to High(Trials_) do
        begin
          Count_ := RectPackOpt_Pack(Items_, Orders_[Trials_[T_].OrderKind],
                                     Trials_[T_].Heuristic, SpaceWidth, SpaceHeight,
                                     True, Placements_);
          if Count_ = 0 then
              Continue;

          RectPackOpt_UsedBounds(Placements_, Used_W_, Used_H_);
          Used_Area_ := Used_W_ * Used_H_;
          Used_Max_Side_ := MaxF(Used_W_, Used_H_);

          if (not Has_Best_) or (Count_ > Best_Count_) or
             ((Count_ = Best_Count_) and
              ((Used_Area_ < Best_Area_ - RectPackOpt_Epsilon) or
               ((Used_Area_ <= Best_Area_ + RectPackOpt_Epsilon) and
                (Used_Max_Side_ < Best_Max_Side_ - RectPackOpt_Epsilon)))) then
            begin
              Has_Best_ := True;
              Best_Count_ := Count_;
              Best_Area_ := Used_Area_;
              Best_Max_Side_ := Used_Max_Side_;
              Best_Used_W_ := Used_W_;
              Best_Used_H_ := Used_H_;
              RectPackOpt_CopyPlacements(Placements_, Best_Placements_);
            end;
        end;
    end
  else
    begin
      // Auto-size: search a geometric sequence of container widths.  The
      // container height is unbounded in practice (sum of item heights + 1
      // guarantees that a simple shelf layout fits).
      if Max_Cell_W_ <= RectPackOpt_Epsilon then
          Max_Cell_W_ := 1.0;
      if Sum_Cell_W_ <= RectPackOpt_Epsilon then
          Sum_Cell_W_ := Max_Cell_W_;
      if Sum_Cell_W_ < Max_Cell_W_ then
          Sum_Cell_W_ := Max_Cell_W_;

      if N_ <= 300 then
          W_Count_ := 16
      else if N_ <= 1200 then
          W_Count_ := 12
      else
          W_Count_ := 8;

      if Sum_Cell_W_ <= Max_Cell_W_ + RectPackOpt_Epsilon then
        begin
          SetLength(Widths_, 1);
          Widths_[0] := Max_Cell_W_;
        end
      else
        begin
          SetLength(Widths_, W_Count_);
          for W_Index_ := 0 to W_Count_ - 1 do
              Widths_[W_Index_] := Max_Cell_W_ *
                Exp(Ln(Sum_Cell_W_ / Max_Cell_W_) * (W_Index_ / (W_Count_ - 1)));
          Widths_[W_Count_ - 1] := Sum_Cell_W_;
        end;

      Total_H_ := Sum_Cell_H_ + 1.0;
      Coarse_Candidates_ := nil;

      // Collect every valid coarse layout.  Placements are not copied here;
      // only metrics are retained, which keeps memory bounded.
      for W_Index_ := 0 to High(Widths_) do
        for T_ := 0 to High(Trials_) do
          begin
            Count_ := RectPackOpt_Pack(Items_, Orders_[Trials_[T_].OrderKind],
                                       Trials_[T_].Heuristic, Widths_[W_Index_],
                                       Total_H_, False, Placements_);
            if Count_ <> N_ then
                Continue;

            Add_Candidate(Widths_[W_Index_], W_Index_, T_);
          end;

      Coarse_Candidates_ := Copy(Candidates_);

      // Refine around the coarse layout chosen by the active objective:
      // shaped near-minimum-area layout for rpoAuto, closest target shape
      // for the explicit orientations.
      if Length(Coarse_Candidates_) > 0 then
        begin
          if OptimizedOrientation = rpoAuto then
              Center_Index_ := RectPackOpt_Select_Shaped(Coarse_Candidates_,
                OptimizedAspectTolerance)
          else
              Center_Index_ := RectPackOpt_Select_Oriented(Coarse_Candidates_,
                OptimizedOrientation, OptimizedAspectTolerance);

          if Center_Index_ >= 0 then
            begin
              W_Index_ := Coarse_Candidates_[Center_Index_].WidthIndex;
              W_Lo_ := Widths_[W_Index_];
              if W_Index_ > 0 then
                  W_Lo_ := Widths_[W_Index_ - 1];
              W_Hi_ := Widths_[W_Index_];
              if W_Index_ < High(Widths_) then
                  W_Hi_ := Widths_[W_Index_ + 1];

              if W_Hi_ > W_Lo_ + RectPackOpt_Epsilon then
                for K_ := 0 to 5 do
                  begin
                    Refine_W_ := W_Lo_ * Exp(Ln(W_Hi_ / W_Lo_) * ((K_ + 1) / 7.0));
                    for T_ := 0 to High(Trials_) do
                      begin
                        Count_ := RectPackOpt_Pack(Items_, Orders_[Trials_[T_].OrderKind],
                                                   Trials_[T_].Heuristic, Refine_W_,
                                                   Total_H_, False, Placements_);
                        if Count_ <> N_ then
                            Continue;

                        Add_Candidate(Refine_W_, -1, T_);
                      end;
                  end;
            end;
        end;

      // Select the final candidate from the coarse and refined sets, then
      // pack it once more to obtain placements.  Selection is deterministic,
      // so this reproduces exactly the metrics used during selection.
      if Length(Candidates_) > 0 then
        begin
          if OptimizedOrientation = rpoAuto then
              Selected_Index_ := RectPackOpt_Select_Shaped(Candidates_,
                OptimizedAspectTolerance)
          else
              Selected_Index_ := RectPackOpt_Select_Oriented(Candidates_,
                OptimizedOrientation, OptimizedAspectTolerance);

          if Selected_Index_ >= 0 then
            begin
              Count_ := RectPackOpt_Pack(Items_,
                Orders_[Trials_[Candidates_[Selected_Index_].Trial].OrderKind],
                Trials_[Candidates_[Selected_Index_].Trial].Heuristic,
                Candidates_[Selected_Index_].ContainerW, Total_H_, False, Placements_);
              if Count_ = N_ then
                begin
                  RectPackOpt_UsedBounds(Placements_, Used_W_, Used_H_);
                  Has_Best_ := True;
                  Best_Area_ := Used_W_ * Used_H_;
                  Best_Max_Side_ := MaxF(Used_W_, Used_H_);
                  Best_Used_W_ := Used_W_;
                  Best_Used_H_ := Used_H_;
                end;
            end;
        end;

      if not Has_Best_ then
        begin
          // Defensive fallback: a shelf layout always fits when the container
          // width is at least the widest cell.
          Count_ := RectPackOpt_PackShelf(Items_, Orders_[0], Max_Cell_W_, Placements_);
          RectPackOpt_UsedBounds(Placements_, Used_W_, Used_H_);
          Has_Best_ := True;
          Best_Area_ := Used_W_ * Used_H_;
          Best_Max_Side_ := MaxF(Used_W_, Used_H_);
          Best_Used_W_ := Used_W_;
          Best_Used_H_ := Used_H_;
        end;
    end;

  // Publish the selected layout back to the item records.
  if Has_Best_ then
    begin
      MaxWidth := Best_Used_W_;
      MaxHeight := Best_Used_H_;
      if Is_Fixed_ then
          Source_ := Best_Placements_
      else
          Source_ := Placements_;

      for I_ := 0 to N_ - 1 do
        if Source_[I_].Placed then
          begin
            FList[I_]^.Rect := RectV2(Source_[I_].Cell[0, 0] + M_,
                                      Source_[I_].Cell[0, 1] + M_,
                                      Source_[I_].Cell[0, 0] + M_ + Items_[I_].OW,
                                      Source_[I_].Cell[0, 1] + M_ + Items_[I_].OH);
            FList[I_]^.error := False;
          end
        else
            FList[I_]^.error := True;
    end
  else
    begin
      MaxWidth := 0;
      MaxHeight := 0;
      for I_ := 0 to N_ - 1 do
          FList[I_]^.error := True;
    end;
end;

