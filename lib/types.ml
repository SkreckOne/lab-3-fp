type point =
  { x : float
  ; y : float
  }

type dif_div_t =
  { p : point
  ; min_x : float
  ; max_x : float
  }

type chosen_algo =
  | Linear
  | Newton
  | Lagrange
