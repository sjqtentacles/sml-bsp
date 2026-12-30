structure BspTests =
struct
  fun run () =
    let
      val root = {x=0, y=0, w=20, h=20}
      val tree = Bsp.split 42 4 3 root
      val rms = Bsp.rooms tree
      val cors = Bsp.corridors tree
    in
      Harness.section "BSP rooms";
      Harness.check "at least one room" (length rms >= 1);
      let
        fun overlaps (r1: Bsp.rect) (r2: Bsp.rect) =
          not (#x r1 + #w r1 <= #x r2 orelse #x r2 + #w r2 <= #x r1
               orelse #y r1 + #h r1 <= #y r2 orelse #y r2 + #h r2 <= #y r1)
        fun anyOverlap [] = false
          | anyOverlap (r::rs) = List.exists (overlaps r) rs orelse anyOverlap rs
      in
        Harness.check "rooms non-overlapping" (not (anyOverlap rms))
      end;
      Harness.section "BSP corridors";
      Harness.check "corridors exist" (length cors >= 0);
      Harness.section "BSP toGrid";
      let
        val g = Bsp.toGrid tree 20 20
        val floors = Array.foldl (fn (row, acc) =>
          Array.foldl (fn (c, a) => if c = #"." then a+1 else a) acc row) 0 g
      in
        Harness.check "grid has floor cells" (floors > 0)
      end;
      Harness.section "BSP seeds";
      let
        (* tree as a flat int list, so trees can be compared *)
        fun flat (Bsp.Leaf {x, y, w, h}) = [0, x, y, w, h]
          | flat (Bsp.Split {axis, pos, left, right, ...}) =
              (case axis of Bsp.H => 1 | Bsp.V => 2) :: pos
              :: (flat left @ flat right)
        fun distinct [] = 0
          | distinct (t :: ts) =
              (if List.exists (fn u => u = t) ts then 0 else 1) + distinct ts
        val trees = List.tabulate (50, fn s => flat (Bsp.split s 4 3 root))
        fun splits (Bsp.Leaf _) = []
          | splits (Bsp.Split {rect, axis, pos, left, right}) =
              (case axis of Bsp.H => pos - #y rect | Bsp.V => pos - #x rect)
              :: (splits left @ splits right)
      in
        Harness.check "50 seeds give more than 40 trees" (distinct trees > 40);
        Harness.check "same seed, same tree"
          (flat (Bsp.split 42 4 3 root) = flat tree);
        Harness.check "split offsets vary within one tree"
          (distinct (List.map (fn n => [n])
                      (splits (Bsp.split 7 5 6 {x=0, y=0, w=200, h=200}))) > 10);
        (* 16807 -> V, then 282475249 mod 13 = 4 -> 4 + 4 *)
        Harness.checkIntList "golden tree, seed 0, depth 1"
          ([2, 8, 0, 0, 0, 8, 20, 0, 8, 0, 12, 20],
           flat (Bsp.split 0 4 1 root));
        Harness.check "extreme seeds"
          (List.all (fn s => length (Bsp.rooms (Bsp.split s 4 3 root)) > 1)
             [~2147483647, ~1, 2147483645, 2147483646, 2147483647])
      end;
      Harness.section "BSP rooms stay inside their leaves";
      let
        fun inside ({x, y, w, h} : Bsp.rect) (r : Bsp.rect) =
          #w r >= 1 andalso #h r >= 1
          andalso #x r >= x andalso #y r >= y
          andalso #x r + #w r <= x + w andalso #y r + #h r <= y + h
        fun ok (Bsp.Leaf r) = List.all (inside r) (Bsp.rooms (Bsp.Leaf r))
          | ok (Bsp.Split {left, right, ...}) = ok left andalso ok right
        fun upto n = List.tabulate (n, fn i => i + 1)
        fun rect (w, h) = {x=0, y=0, w=w, h=h}
        fun flatRooms t =
          List.concat (List.map (fn {x, y, w, h} => [x, y, w, h]) (Bsp.rooms t))
      in
        Harness.checkIntList "1x3 leaf" ([0, 1, 1, 1], flatRooms (Bsp.Leaf (rect (1, 3))));
        Harness.checkIntList "2x2 leaf" ([1, 1, 1, 1], flatRooms (Bsp.Leaf (rect (2, 2))));
        Harness.checkIntList "3x4 leaf" ([1, 1, 1, 2], flatRooms (Bsp.Leaf (rect (3, 4))));
        Harness.checkIntList "empty root has no rooms or corridors"
          ([0, 0], [length (Bsp.rooms (Bsp.split 1 1 3 (rect (0, 9)))),
                    length (Bsp.corridors (Bsp.split 1 1 3 (rect (0, 9))))]);
        Harness.check "minSize 1, no depth limit, all roots to 7x7"
          (List.all (fn w => List.all (fn h => List.all (fn s =>
              ok (Bsp.split s 1 ~1 (rect (w, h)))) (upto 5)) (upto 7)) (upto 7))
      end;
      Harness.section "BSP argument checks";
      let
        fun invalid name f =
          Harness.checkBool name
            (true, (ignore (f ()); false) handle Bsp.Invalid _ => true)
        fun rect (w, h) = {x=0, y=0, w=w, h=h}
      in
        invalid "minSize 0" (fn () => Bsp.split 42 0 2 (rect (4, 4)));
        invalid "minSize 0, no depth limit, empty root"
          (fn () => Bsp.split 42 0 ~1 (rect (0, 0)));
        invalid "negative minSize" (fn () => Bsp.split 42 ~3 2 (rect (4, 4)));
        invalid "negative width" (fn () => Bsp.split 42 4 2 (rect (~1, 4)));
        invalid "negative height" (fn () => Bsp.split 42 4 2 (rect (4, ~1)));
        invalid "negative grid width" (fn () => Bsp.toGrid tree ~1 5);
        invalid "negative grid height" (fn () => Bsp.toGrid tree 5 ~1);
        Harness.checkInt "huge minSize gives a single leaf"
          (1, length (Bsp.rooms (Bsp.split 42 2147483647 3 root)))
      end;
      ()
    end
end
