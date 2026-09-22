
let pat = "^([a-z]+)://([^/]+)(/[^?#]*)?([?][^#]*)?(#.*)?$"
let inputs =
  [ "https://example.com/path/to/x?q=1#frag"; "ftp://host"; "nope";
    "http://a.b.c/d/e/f"; "s3://bucket/key?x=y" ]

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

let () =
  let n = 20_000 in
    let (_, t_rt_first) = time (fun () ->
      let re = Re.compile (Re.Pcre.re pat) in
      List.iter (fun s -> ignore (Re.execp re s)) inputs) in
  let cold = $( Re_staged.pcre "^([a-z]+)://([^/]+)(/[^?#]*)?([?][^#]*)?(#.*)?$" ) in
  let (_, t_cold_first) = time (fun () ->
      List.iter (fun s -> ignore (Re.execp cold s)) inputs) in
  let warm = $( Re_staged.pcre ~warm:256 "^([a-z]+)://([^/]+)(/[^?#]*)?([?][^#]*)?(#.*)?$" ) in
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
    t_rt t_cold t_warm
