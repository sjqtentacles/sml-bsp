signature BSP =
sig
  type rect = {x: int, y: int, w: int, h: int}
  datatype axis = H | V
  datatype tree
    = Leaf of rect
    | Split of {rect: rect, axis: axis, pos: int, left: tree, right: tree}

  (* Raised by split and toGrid on arguments that make no sense. *)
  exception Invalid of string

  (* split seed minSize maxDepth rootRect

     The seed picks the layout; the same seed always gives the same tree.
     No leaf is made narrower or lower than minSize. A negative maxDepth means
     no depth limit. An empty root (width or height 0) is never split.
     Raises Invalid if minSize < 1 or the root has a negative width or height. *)
  val split : int -> int -> int -> rect -> tree

  (* one room per non-empty leaf, inside the leaf and slightly inset (a leaf
     only 1 cell across is not inset in that dimension) *)
  val rooms : tree -> rect list

  (* line segments (x1,y1, x2,y2) connecting sibling rooms *)
  val corridors : tree -> (int * int * int * int) list

  (* render to 2D char grid: '#'=wall '.'=floor
     Raises Invalid if the grid width or height is negative. *)
  val toGrid : tree -> int -> int -> char array array
end
