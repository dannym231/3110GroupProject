val render :
  width:int -> rows:int -> View_input.t -> View_state.t -> View_style.doc

val scroll_limit : width:int -> rows:int -> View_input.t -> View_state.t -> int
