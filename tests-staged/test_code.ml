
$let pcre : string list =
  [ "a+(b|c)"; "^[a-z]+-[0-9]{2,4}$"; "(foo|bar)*baz"; "([a-c]+)([x-z]*)"; "a.c";
    "^([a-z]+)://([^/]+)(/[^?#]*)?([?][^#]*)?(#.*)?$"; "\\bfoo\\b"; "x\\Z"; "^$"; "";
    "(a|b)*abb"; "[^a]"; "\\w+\\s\\w+"; "a*"; "\\Bx"; "colou?r"; "^abc"; "abc$"; "^\\s*$";
    "a|b|c|d"; "(ab)+c"; "a.*b"; "a.*?b"; "\\d{3}-\\d{4}"; "[[:alpha:]]+" ]

$let combinators : (string * Re.t) list =
  [ "no_case abc", Re.no_case (Re.str "abc");
    "bol a eol", Re.seq [ Re.bol; Re.char 'a'; Re.eol ];
    "a leol", Re.seq [ Re.char 'a'; Re.leol ];
    "bow ab eow", Re.seq [ Re.bow; Re.str "ab"; Re.eow ];
    "start a stop", Re.seq [ Re.start; Re.char 'a'; Re.stop ];
    "not_boundary b", Re.seq [ Re.not_boundary; Re.char 'b' ];
    "shortest a.*", Re.shortest (Re.seq [ Re.char 'a'; Re.rep Re.any ]);
    "bos a*? b", Re.seq [ Re.bos; Re.non_greedy (Re.rep (Re.char 'a')); Re.char 'b' ];
    "compl", Re.compl [ Re.char 'a'; Re.rg 'x' 'z' ];
    "high nl", Re.seq [ Re.rg '\128' '\255'; Re.char '\n' ];
    "high run", Re.rep1 (Re.rg '\128' '\255');
    "eos", Re.seq [ Re.char 'a'; Re.eos ];
    "whole_string", Re.whole_string (Re.rep1 (Re.alt [ Re.char 'a'; Re.char 'b' ]));
    "word", Re.word (Re.str "ab");
    "mark", snd (Re.mark (Re.str "ab"));
    "nest group", Re.rep1 (Re.nest (Re.alt [ Re.group (Re.str "a"); Re.str "b" ]));
    "longest", Re.longest (Re.alt [ Re.str "a"; Re.str "ab" ]);
    "empty", Re.empty;
    "epsilon", Re.epsilon;
    "perl \\Z", Re.Perl.re ~opts:[ `Dollar_endonly ] "a$";
    "perl caseless", Re.Perl.re ~opts:[ `Caseless ] "ab+c";
    "perl multiline", Re.Perl.re ~opts:[ `Multiline ] "^ab$";
    "posix classes", Re.Posix.re "[[:alpha:]]+[[:digit:]]*";
    "glob", Re.Glob.glob "*.ml" ]

$let regexes : (bool * string * Re.t) list =
  List.map (fun p -> (true, p, Re.Pcre.re p)) pcre
  @ List.map (fun (n, r) -> (false, n, r)) combinators

$let modes : (string * Re_staged.options) list =
  [ "table", Re_staged.default_options;
    "ranges", { Re_staged.default_options with match_type = `ranges };
    "table/no-null", { Re_staged.default_options with null_optimization = false };
    "ranges/no-null", { Re_staged.default_options with match_type = `ranges; null_optimization = false } ]

$let entry : string * Re_staged.options -> bool * string * Re.t ->
  (string * bool * string * Re.re option * (string -> bool) * (?pos:int -> ?len:int -> string -> bool)) expr =
  fun (mode, options) (is_pcre, name, r) ->
  let frozen = match Re_staged.t_ r with e -> Some e | exception Invalid_argument _ -> None in
  << ($(Expr.string mode), $(Expr.bool is_pcre), $(Expr.string name), $(Expr.option frozen),
      $(Re_staged.execp_code ~options r), $(Re_staged.execp_code_pos ~options r)) >>

let matchers =
  $( Expr.list (List.concat_map (fun mode -> List.map (entry mode) regexes) modes) )

let fixed_inputs =
  [ ""; "a"; "b"; "\n"; "\n\n"; "a\n"; "ab\n"; "abc"; "aab"; "ac"; "xyz"; "aaa"; "abcabc"; "xxacx";
    "abc-12"; "abc-12345"; "x-999"; "X-99"; "-12"; "abc-"; "baz"; "foobaz"; "barfoobaz"; "foobar";
    "abcxyz"; "aax"; "zz"; "cby"; "a-c"; "abbc"; "foo bar"; "afoo"; "foo"; " foo "; "x"; "x\n"; "xx\n";
    "a b"; "ab"; " ab "; "ab ab"; "colour"; "color"; "abb"; "aabb"; "babb"; "\255\n"; "\128"; "\200x";
    "ABC"; "aBc"; "https://example.com/path?q=1#f"; "ftp://host"; "nope"; "a://b"; "A://b";
    "\000"; "a\000b"; "\000\n"; "\n\000"; "a\n\n"; "\na"; "123-4567"; "x.ml"; ".ml"; "  \t "; "a\nb\n" ]

let random_inputs =
  let st = Random.State.make [| 42 |] in
  let alphabet = "abcxyz-01 \n\t_:/?#\000\128\255fobrFO." in
  List.init 300 (fun i ->
    String.init (i mod 14) (fun _ -> alphabet.[Random.State.int st (String.length alphabet)]))

let inputs = fixed_inputs @ random_inputs
let checks = ref 0

let fail mode name s what expected got =
  failwith
    (Printf.sprintf "%s %S: %s mismatch on %S: re %b, code %b" mode name what s expected got)

let check mode name rt (code : string -> bool) (code_pos : ?pos:int -> ?len:int -> string -> bool) =
  List.iter
    (fun s ->
      let e = Re.execp rt s in
      incr checks;
      if code s <> e then fail mode name s "execp_code" e (code s);
      if code_pos s <> e then fail mode name s "execp_code_pos (no args)" e (code_pos s);
      let n = String.length s in
      for pos = 0 to n + 1 do
        for len = -1 to n - pos do
          if pos + len <= n then begin
            let e = Re.execp ~pos ~len rt s in
            incr checks;
            if code_pos ~pos ~len s <> e
            then fail mode name s (Printf.sprintf "execp_code_pos ~pos:%d ~len:%d" pos len) e
                   (code_pos ~pos ~len s)
          end
        done
      done)
    inputs

let () =
  let unfrozen = ref 0 in
  List.iter
    (fun (mode, is_pcre, name, frozen, code, code_pos) ->
      (match frozen with
       | Some rt -> check mode name rt code code_pos
       | None ->
                  assert (name = "mark");
         incr unfrozen;
         check (mode ^ "/runtime") name (Re.compile (snd (Re.mark (Re.str "ab")))) code code_pos);
            if is_pcre then check (mode ^ "/runtime") name (Re.compile (Re.Pcre.re name)) code code_pos)
    matchers;
  assert (!unfrozen = $(Expr.int (List.length modes)));
    let _, _, _, _, _, code_pos = List.hd matchers in
  List.iter
    (fun (pos, len) ->
      match code_pos ~pos ~len "abc" with
      | _ -> failwith "execp_code_pos: out-of-bounds range accepted"
      | exception Invalid_argument _ -> ())
    [ (-1, -1); (0, -2); (0, 4); (4, 0); (2, 2) ];
    let module D = Re.Program.Dfa in
  let re = Re.compile (Re.Pcre.re "a+(b|c)") in
  assert (D.of_re ~max_states:1 re = None);
  (match D.of_re ~max_states:256 re with
   | None -> assert false
   | Some d ->
     assert (D.nstates d > 0 && D.nstates d <= 256);
     assert (D.lnl d = None);
     assert (D.status d (D.initial d ~prev:None) = D.Running);
     assert (D.color d 'a' <> D.color d 'b'));
  (match D.of_re ~max_states:256 (Re.compile (Re.Pcre.re "x\\Z")) with
   | Some d -> assert (D.lnl d <> None)
   | None -> assert false);
  Printf.printf "re.staged compile-to-code battery: all ok (%d matchers, %d checks)\n"
    (List.length matchers) !checks
