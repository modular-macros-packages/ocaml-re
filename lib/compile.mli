type re

module Stream : sig
  type t

  type 'a feed =
    | Ok of 'a
    | No_match

  val create : re -> t
  val feed : t -> string -> pos:int -> len:int -> t feed
  val finalize : t -> string -> pos:int -> len:int -> bool

  module Group : sig
    type stream := t
    type t

    module Match : sig
      type t

      val get : t -> int -> string option
      val test_mark : t -> Pmark.t -> bool
    end

    val create : stream -> t
    val feed : t -> string -> pos:int -> len:int -> t feed
    val finalize : t -> string -> pos:int -> len:int -> Match.t feed
    val no_match_starts_before : t -> int
  end
end

type match_info =
  | Match of Group.t
  | Failed
  | Running of { no_match_starts_before : int }

val match_str_no_bounds
  :  groups:bool
  -> partial:bool
  -> re
  -> string
  -> pos:int
  -> len:int
  -> match_info

val match_str
  :  groups:bool
  -> partial:bool
  -> re
  -> string
  -> pos:int
  -> len:int
  -> match_info

val match_str_p : re -> string -> pos:int -> len:int -> bool
val compile : Ast.t -> re
val group_count : re -> int
val group_names : re -> (string * int) list
val pp_re : re Fmt.t

(** The frozen-program representation: a compiled regex minus its
    runtime artifacts, as pure immutable data.  Unstable; exists for
    the staged layer (compile-time lifting of compiled regexes). *)
module Program : sig
  type t

  val of_re : ?warm:int -> re -> t
  val to_re : t -> re

  (** The automaton the lazy matcher would build, determinized eagerly
      over the colour alphabet under a state budget, keeping only what
      predicate (boolean) matching needs: each state's status and
      transitions.  Exists for the staged layer's compile-to-code path
      ([Re_staged.execp_code]); unstable.

      Boundary contexts -- the byte before the match start, which
      selects the initial state, and the byte after the end of input,
      which the final check consults -- are given by colour, [None]
      standing for the edge of the string. *)
  module Dfa : sig
    type t

    type status =
      | Failed (** no match can start or continue: matching stops with [false] *)
      | Match (** a match is certain: matching stops with [true] *)
      | Running

    (** [None] if the automaton has more than [max_states] states. *)
    val of_re : max_states:int -> re -> t option

    val ncolor : t -> int

    (** The colour of a byte, in [0, ncolor). *)
    val color : t -> char -> int

    (** For regexes using [leol]: the colour of a newline that ends the
        input (never returned by [color]).  The transition on it
        consumes that newline; as a boundary it is the context of a
        position just before it. *)
    val lnl : t -> int option

    val nstates : t -> int
    val status : t -> int -> status

    (** [transition t st c]: the state entered from [Running] state
        [st] on a byte of colour [c].  Undefined for break states. *)
    val transition : t -> int -> int -> int

    (** The start state when the byte before the match start has
        colour [prev] ([None]: the match starts at the beginning of
        the string).  Always [Running]. *)
    val initial : t -> prev:int option -> int

    (** Whether [Running] state [st] accepts when the input ends there
        and the byte after has colour [next] ([None]: the end of the
        string). *)
    val final : t -> int -> next:int option -> bool
  end
end
