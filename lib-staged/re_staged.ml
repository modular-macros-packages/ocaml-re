
$let t_ : ?warm:int -> Re.t -> Re.re expr = fun ?(warm = 0) t ->
  let p = Re.Program.of_re ~warm (Re.compile t) in
  << Re.Program.to_re $(Expr.unsafe_lift_constant p) >>

$let pcre : ?warm:int -> string -> Re.re expr = fun ?(warm = 0) pat -> t_ ~warm (Re.Pcre.re pat)
$let posix : ?warm:int -> string -> Re.re expr = fun ?(warm = 0) pat -> t_ ~warm (Re.Posix.re pat)
$let emacs : ?warm:int -> string -> Re.re expr = fun ?(warm = 0) pat -> t_ ~warm (Re.Emacs.re pat)
$let glob : ?warm:int -> string -> Re.re expr = fun ?(warm = 0) pat -> t_ ~warm (Re.Glob.glob pat)


module D = Re.Program.Dfa

type options =
  { match_type : [ `table | `ranges ]
      ; null_optimization : bool
      ; max_states : int
      }

$let default_options : options =
  { match_type = `table; null_optimization = true; max_states = 256 }

$let dfa : options -> Re.t -> D.t = fun options r ->
  match Re.Program.Dfa.of_re ~max_states:options.max_states (Re.compile (Re.no_group r)) with
  | Some d -> d
  | None ->
    failwith
      (Printf.sprintf
         "Re_staged.execp_code: the regex's DFA has more than %d states; raise \
          max_states in ?options, or match with the interpreter (Re_staged.t_)"
         options.max_states)

$let classes : D.t -> Charset.t array = fun d ->
  let a = Array.make (Re.Program.Dfa.ncolor d) Charset.empty in
  for i = 0 to 255 do
    let ch = Char.chr i in
    let c = Re.Program.Dfa.color d ch in
    a.(c) <- Charset.add ch a.(c)
  done;
  a

$let group_colors : 'v. D.t -> Charset.t array -> (int -> 'v) -> ('v * Charset.t) list =
  fun d classes f ->
  let acc = ref [] in
  for c = 0 to Re.Program.Dfa.ncolor d - 1 do
    if not (Charset.is_empty classes.(c)) then begin
      let v = f c in
      match List.assoc_opt v !acc with
      | Some cs -> acc := (v, Charset.union cs classes.(c)) :: List.remove_assoc v !acc
      | None -> acc := (v, classes.(c)) :: !acc
    end
  done;
  List.rev !acc

$let ifmem : 'a. options -> char expr -> ('a expr * Charset.t) list -> 'a expr =
  fun options c cases ->
  match cases with
  | [ (e, _) ] -> e
  | _ ->
    Charmatch.ifmem ~options:{ Charmatch.match_type = options.match_type } c
      (List.map (fun (e, cs) -> (cs, e)) cases)

$let enter : 'f. D.t -> (int -> 'f expr) -> int -> ('f expr -> bool expr) -> bool expr =
  fun d self j call ->
  match Re.Program.Dfa.status d j with
  | Re.Program.Dfa.Failed -> << false >>
  | Re.Program.Dfa.Match -> << true >>
  | Re.Program.Dfa.Running -> call (self j)

$let after_lnl : D.t -> int -> int -> bool = fun d k l ->
  let j = Re.Program.Dfa.transition d k l in
  match Re.Program.Dfa.status d j with
  | Re.Program.Dfa.Failed -> false
  | Re.Program.Dfa.Match -> true
  | Re.Program.Dfa.Running -> Re.Program.Dfa.final d j ~next:None

$let all_equal : 'v. 'v -> 'v list -> bool = fun v l -> List.for_all (fun v' -> v' = v) l

$let whole : options -> D.t -> (string -> bool) expr = fun options d ->
  let classes = classes d in
  let lnl = Re.Program.Dfa.lnl d in
    let at_last =
    match lnl with
    | None -> Charset.singleton '\000'
    | Some _ -> Charset.of_list [ '\000'; '\n' ]
  in
  Letrec.letrec_repr
    (fun self k ->
      << fun s pos last ->
        $(let eof =
            let a = Re.Program.Dfa.final d k ~next:None in
            match lnl with
            | None -> Expr.bool a
            | Some l ->
              let b = after_lnl d k l in
              if a = b then Expr.bool a
              else << if last = String.length s then $(Expr.bool a) else $(Expr.bool b) >>
          in
          let cases =
            List.map
              (fun (j, cs) -> (enter d self j (fun f -> << $f s (pos + 1) last >>), cs))
              (group_colors d classes (Re.Program.Dfa.transition d k))
          in
          if options.null_optimization then
            ifmem options << String.unsafe_get s pos >>
              (List.concat_map
                 (fun (rhs, cs) ->
                   let ending = Charset.inter cs at_last in
                   if Charset.is_empty ending then [ (rhs, cs) ]
                   else
                     (<< if pos = last then $eof else $rhs >>, ending)
                     :: (let rest = Charset.diff cs at_last in
                         if Charset.is_empty rest then [] else [ (rhs, rest) ]))
                 cases)
          else
            << if pos < last then $(ifmem options << String.unsafe_get s pos >> cases)
               else $eof >>) >>)
    (fun self ->
      << fun s ->
        let last =
          $(match lnl with
            | None -> << String.length s >>
            | Some _ ->
              << let n = String.length s in
                 if n > 0 && String.unsafe_get s (n - 1) = '\n' then n - 1 else n >>)
        in
        $(enter d self (Re.Program.Dfa.initial d ~prev:None) (fun f -> << $f s 0 last >>)) >>)

$let range : options -> D.t -> (?pos:int -> ?len:int -> string -> bool) expr =
  fun options d ->
  let classes = classes d in
  let lnl = Re.Program.Dfa.lnl d in
  Letrec.letrec_repr
    (fun self k ->
      << fun s pos last stop ->
        if pos < last then
          $(ifmem options << String.unsafe_get s pos >>
              (List.map
                 (fun (j, cs) -> (enter d self j (fun f -> << $f s (pos + 1) last stop >>), cs))
                 (group_colors d classes (Re.Program.Dfa.transition d k))))
        else
          $(let none = Re.Program.Dfa.final d k ~next:None in
            let by_color = group_colors d classes (fun c -> Re.Program.Dfa.final d k ~next:(Some c)) in
            let at_lnl =
              match lnl with
              | None -> []
              | Some l -> [ after_lnl d k l; Re.Program.Dfa.final d k ~next:(Some l) ]
            in
            if all_equal none (at_lnl @ List.map fst by_color) then Expr.bool none
            else
              let dispatch =
                ifmem options << String.unsafe_get s last >>
                  (List.map (fun (v, cs) -> (Expr.bool v, cs)) by_color)
              in
              let before_end =
                match lnl with
                | None -> dispatch
                | Some l ->
                  << if last <> stop then $(Expr.bool (after_lnl d k l))
                     else if last = String.length s - 1 && String.unsafe_get s last = '\n'
                     then $(Expr.bool (Re.Program.Dfa.final d k ~next:(Some l)))
                     else $dispatch >>
              in
              << if last = String.length s then $(Expr.bool none) else $before_end >>) >>)
    (fun self ->
      << fun ?(pos = 0) ?(len = -1) s ->
        let slen = String.length s in
        if pos < 0 || len < -1 || pos + len > slen then invalid_arg "Re.exec: out of bounds";
        let stop = if len = -1 then slen else pos + len in
        let last =
          $(match lnl with
            | None -> << stop >>
            | Some _ ->
              << if stop = slen && stop > pos && String.unsafe_get s (stop - 1) = '\n'
                 then stop - 1 else stop >>)
        in
        $(let start j = enter d self j (fun f -> << $f s pos last stop >>) in
          let none = Re.Program.Dfa.initial d ~prev:None in
          let by_color = group_colors d classes (fun c -> Re.Program.Dfa.initial d ~prev:(Some c)) in
          let at_lnl =
            match lnl with
            | None -> []
            | Some l -> [ Re.Program.Dfa.initial d ~prev:(Some l) ]
          in
          if all_equal none (at_lnl @ List.map fst by_color) then start none
          else
            let dispatch =
              ifmem options << String.unsafe_get s (pos - 1) >>
                (List.map (fun (j, cs) -> (start j, cs)) by_color)
            in
            let after_start =
              match lnl with
              | None -> dispatch
              | Some l ->
                << if pos = slen && String.unsafe_get s (pos - 1) = '\n'
                   then $(start (Re.Program.Dfa.initial d ~prev:(Some l)))
                   else $dispatch >>
            in
                        << if pos = 0 || pos > slen then $(start none) else $after_start >>) >>)

$let execp_code : ?options:options -> Re.t -> (string -> bool) expr =
  fun ?(options = default_options) r -> whole options (dfa options r)

$let execp_code_pos : ?options:options -> Re.t -> (?pos:int -> ?len:int -> string -> bool) expr =
  fun ?(options = default_options) r -> range options (dfa options r)
