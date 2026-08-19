
macro t_ : ?warm:int -> Re.t -> Re.re expr = fun ?(warm = 0) t ->
  let p = Re.Program.of_re ~warm (Re.compile t) in
  << Re.Program.to_re $(Expr.unsafe_lift_constant p) >>

macro pcre : ?warm:int -> string -> Re.re expr = fun ?(warm = 0) pat -> t_ ~warm (Re.Pcre.re pat)
macro posix : ?warm:int -> string -> Re.re expr = fun ?(warm = 0) pat -> t_ ~warm (Re.Posix.re pat)
macro emacs : ?warm:int -> string -> Re.re expr = fun ?(warm = 0) pat -> t_ ~warm (Re.Emacs.re pat)
macro glob : ?warm:int -> string -> Re.re expr = fun ?(warm = 0) pat -> t_ ~warm (Re.Glob.glob pat)
