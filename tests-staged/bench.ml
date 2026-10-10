
$let pat_ : string = "^([a-z]+)://([^/]+)(/[^?#]*)?([?][^#]*)?(#.*)?$"

let pat = $(Expr.string pat_)

let inputs =
  [ "https://example.com/path/to/x?q=1#frag"; "ftp://host"; "nope";
    "http://a.b.c/d/e/f"; "s3://bucket/key?x=y" ]

let long_inputs =
  List.map (fun s -> s ^ String.make 400 'x') [ "https://example.com/p?"; "http://h/" ]
  @ [ "https://" ^ String.make 400 'h' ^ "/" ^ String.make 200 'p' ]

let time f =
  let t0 = Unix.gettimeofday () in
  let r = f () in
  (r, Unix.gettimeofday () -. t0)

let steady re n =
  let acc = ref 0 in
  for _ = 1 to n do
    List.iter (fun s -> if Re.execp re s then incr acc) inputs
  done;
  !acc

let code_table = $( Re_staged.execp_code (Re.Pcre.re pat_) )
let code_ranges =
  $( Re_staged.execp_code ~options:{ Re_staged.default_options with match_type = `ranges }
       (Re.Pcre.re pat_) )
let code_table_plain =
  $( Re_staged.execp_code ~options:{ Re_staged.default_options with null_optimization = false }
       (Re.Pcre.re pat_) )
let code_ranges_plain =
  $( Re_staged.execp_code
       ~options:{ Re_staged.default_options with match_type = `ranges; null_optimization = false }
       (Re.Pcre.re pat_) )

let throughput name f set n =
  let chars = List.fold_left (fun a s -> a + String.length s) 0 set in
  ignore (List.map f set);
  let t0 = Unix.gettimeofday () in
  let acc = ref 0 in
  for _ = 1 to n do List.iter (fun s -> if f s then incr acc) set done;
  let dt = Unix.gettimeofday () -. t0 in
  Printf.printf "  %-20s %8.1f ns/call-set  %5.2f ns/char  (acc %d)\n" name
    (dt *. 1e9 /. float n) (dt *. 1e9 /. float (n * chars)) !acc

let () =
  let n = 20_000 in
    let (_, t_rt_first) = time (fun () ->
      let re = Re.compile (Re.Pcre.re pat) in
      List.iter (fun s -> ignore (Re.execp re s)) inputs) in
  let cold = $( Re_staged.pcre pat_ ) in
  let (_, t_cold_first) = time (fun () ->
      List.iter (fun s -> ignore (Re.execp cold s)) inputs) in
  let warm = $( Re_staged.pcre ~warm:256 pat_ ) in
  let (_, t_warm_first) = time (fun () ->
      List.iter (fun s -> ignore (Re.execp warm s)) inputs) in
  Printf.printf "first-use (compile where applicable + 5 matches):\n";
  Printf.printf "  runtime compile : %8.1f us\n" (t_rt_first *. 1e6);
  Printf.printf "  frozen cold     : %8.1f us\n" (t_cold_first *. 1e6);
  Printf.printf "  frozen warm     : %8.1f us\n" (t_warm_first *. 1e6);
  let rt = Re.compile (Re.Pcre.re pat) in
  let a0 = steady rt 1 and a1 = steady cold 1 and a2 = steady warm 1 in
  assert (a0 = a1 && a1 = a2);
  let (_, t_rt) = time (fun () -> ignore (steady rt n)) in
  let (_, t_cold) = time (fun () -> ignore (steady cold n)) in
  let (_, t_warm) = time (fun () -> ignore (steady warm n)) in
  Printf.printf "steady state (%d x %d matches):\n" n (List.length inputs);
  Printf.printf "  runtime  : %.3f s\n  cold     : %.3f s\n  warm     : %.3f s\n"
    t_rt t_cold t_warm;
    List.iter (fun s ->
      let e = Re.execp rt s in
      List.iter (fun (name, f) ->
          if f s <> e then failwith (Printf.sprintf "%s disagrees with Re.execp on %S" name s))
        [ "code table", code_table; "code ranges", code_ranges;
          "code table (plain)", code_table_plain; "code ranges (plain)", code_ranges_plain ])
    (inputs @ long_inputs @ [ ""; "a://b"; "a:/b"; "A://b"; "\n"; "http://h\n" ]);
  List.iter (fun (label, set, n) ->
      Printf.printf "%s:\n" label;
      throughput "re runtime" (Re.execp rt) set n;
      throughput "re frozen cold" (Re.execp cold) set n;
      throughput "re frozen warm" (Re.execp warm) set n;
      throughput "code table" code_table set n;
      throughput "code ranges" code_ranges set n;
      throughput "code table (plain)" code_table_plain set n;
      throughput "code ranges (plain)" code_ranges_plain set n)
    [ "short inputs (5 URLs)", inputs, 400_000;
      "long inputs (3 x ~420-610 chars)", long_inputs, 40_000 ]
