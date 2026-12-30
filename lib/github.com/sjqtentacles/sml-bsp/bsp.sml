structure Bsp :> BSP =
struct
  type rect = {x: int, y: int, w: int, h: int}
  datatype axis = H | V
  datatype tree
    = Leaf of rect
    | Split of {rect: rect, axis: axis, pos: int, left: tree, right: tree}

  exception Invalid of string

  (* Park-Miller "minimal standard" generator: state * 16807 mod (2^31 - 1),
     with the state in [1, 2^31 - 2]. Schrage's split (q = 127773, r = 2836)
     keeps every intermediate value within a 32-bit int. *)
  fun initState seed = seed mod 2147483646 + 1

  fun nextState s =
    let
      val t = 16807 * (s mod 127773) - 2836 * (s div 127773)
    in
      if t > 0 then t else t + 2147483647
    end

  (* Generate int in [lo, hi] *)
  fun range state lo hi =
    let
      val next = nextState state
    in
      (lo + next mod (hi - lo + 1), next)
    end

  (* Returns the tree and the generator state after it, so that the right
     subtree carries on where the left one stopped. *)
  fun build state minSize maxDepth r =
    let
      val {x, y, w, h} = r
      (* same as h >= 2 * minSize, without the product overflowing *)
      val canSplitH = h div 2 >= minSize
      val canSplitV = w div 2 >= minSize
    in
      if maxDepth = 0 orelse w = 0 orelse h = 0
         orelse (not canSplitH andalso not canSplitV)
      then (Leaf r, state)
      else
        let
          val (axisChoice, state1) = range state 0 1
          val axis =
            if canSplitH andalso canSplitV
            then (if axisChoice = 0 then H else V)
            else if canSplitH then H
            else V
          val (leftRect, rightRect, pos, state2) =
            case axis of
              H =>
                let
                  val (p, s) = range state1 (y + minSize) (y + h - minSize)
                in
                  ({x=x, y=y, w=w, h=p-y},
                   {x=x, y=p, w=w, h=y+h-p},
                   p, s)
                end
            | V =>
                let
                  val (p, s) = range state1 (x + minSize) (x + w - minSize)
                in
                  ({x=x, y=y, w=p-x, h=h},
                   {x=p, y=y, w=x+w-p, h=h},
                   p, s)
                end
          val (leftTree, state3)  = build state2 minSize (maxDepth - 1) leftRect
          val (rightTree, state4) = build state3 minSize (maxDepth - 1) rightRect
        in
          (Split {rect=r, axis=axis, pos=pos, left=leftTree, right=rightTree},
           state4)
        end
    end

  fun split seed minSize maxDepth (r : rect) =
    if minSize < 1 then raise Invalid "split: minSize must be at least 1"
    else if #w r < 0 orelse #h r < 0
    then raise Invalid "split: negative width or height"
    else #1 (build (initState seed) minSize maxDepth r)

  (* Inset one dimension of a leaf by a cell; a leaf 1 cell across has no
     space for the inset, so its room is the leaf itself. *)
  fun inset (pos, len) =
    if len = 1 then (pos, 1) else (pos + 1, Int.max (1, len - 2))

  fun rooms (Leaf {x, y, w, h}) =
        if w < 1 orelse h < 1 then []
        else
          let
            val (rx, rw) = inset (x, w)
            val (ry, rh) = inset (y, h)
          in
            [{x=rx, y=ry, w=rw, h=rh}]
          end
    | rooms (Split {left, right, ...}) = rooms left @ rooms right

  fun centerOf ({x, y, w, h} : rect) = (x + w div 2, y + h div 2)

  fun anyRoom (Leaf r) = r
    | anyRoom (Split {left, ...}) = anyRoom left

  fun corridors (Leaf _) = []
    | corridors (Split {left, right, ...}) =
        let
          val lRoom = anyRoom left
          val rRoom = anyRoom right
          val (lx, ly) = centerOf lRoom
          val (rx, ry) = centerOf rRoom
        in
          (lx, ly, rx, ry) :: corridors left @ corridors right
        end

  fun toGrid tree gridW gridH =
    if gridW < 0 orelse gridH < 0
    then raise Invalid "toGrid: negative width or height"
    else
    let
      val grid = Array.tabulate (gridH, fn _ => Array.array (gridW, #"#"))
      fun setCell cx cy ch =
        if cx >= 0 andalso cx < gridW andalso cy >= 0 andalso cy < gridH
        then Array.update (Array.sub (grid, cy), cx, ch)
        else ()
      fun fillRoom ({x, y, w, h} : rect) =
        let
          fun fillRow j =
            if j >= y + h then ()
            else
              let
                fun fillCol i =
                  if i >= x + w then ()
                  else (setCell i j #"."; fillCol (i + 1))
              in
                fillCol x; fillRow (j + 1)
              end
        in
          fillRow y
        end
      fun drawCorridor (x1, y1, x2, y2) =
        let
          fun drawH cx =
            if cx = x2 then setCell cx y1 #"."
            else (setCell cx y1 #"."; drawH (if cx < x2 then cx + 1 else cx - 1))
          fun drawV cy =
            if cy = y2 then setCell x2 cy #"."
            else (setCell x2 cy #"."; drawV (if cy < y2 then cy + 1 else cy - 1))
        in
          drawH x1; drawV y1
        end
      val rms  = rooms tree
      val cors = corridors tree
    in
      List.app fillRoom rms;
      List.app drawCorridor cors;
      grid
    end
end
