
let patterns_inputs = [
  "a+(b|c)",        ["aab"; "ac"; "xyz"; "aaa"; ""; "abcabc"; "xxacx"];
  "^[a-z]+-[0-9]{2,4}$", ["abc-12"; "abc-12345"; "x-999"; "X-99"; "-12"; "abc-"];
  "(foo|bar)*baz",  ["baz"; "foobaz"; "barfoobaz"; "foobar"; "bazbaz"];
  "([a-c]+)([x-z]*)", ["abcxyz"; "aax"; "zz"; ""; "cby"];
  "a.c",            ["abc"; "a-c"; "ac"; "abbc"];
] [@@warning "-32"]

let runtime pat = Re.compile (Re.Pcre.re pat)

let show_groups g =
  String.concat ";"
    (Array.to_list (Array.map (fun (a, b) -> Printf.sprintf "%d,%d" a b)
                      (Re.Group.all_offset g)))

let check name frozen pat inputs =
  let rt = runtime pat in
  List.iter (fun s ->
      let fe = Re.execp frozen s and re_ = Re.execp rt s in
      if fe <> re_ then failwith (Printf.sprintf "%s: execp mismatch on %S" name s);
      (match Re.exec_opt frozen s, Re.exec_opt rt s with
       | None, None -> ()
       | Some gf, Some gr ->
         if show_groups gf <> show_groups gr
         then failwith (Printf.sprintf "%s: group mismatch on %S: %s vs %s"
                          name s (show_groups gf) (show_groups gr))
       | _ -> failwith (Printf.sprintf "%s: exec_opt disagreement on %S" name s)))
    inputs

let f1 = $( Re_staged.pcre "a+(b|c)" )
let f2 = $( Re_staged.pcre "^[a-z]+-[0-9]{2,4}$" )
let f3 = $( Re_staged.pcre "(foo|bar)*baz" )
let f4 = $( Re_staged.pcre "([a-c]+)([x-z]*)" )
let f5 = $( Re_staged.pcre "a.c" )
let f6 = $( Re_staged.posix "[[:alpha:]]+[[:digit:]]*" )

let w1 = $( Re_staged.pcre ~warm:64 "a+(b|c)" )
let w1s = $( Re_staged.pcre ~warm:2 "a+(b|c)" )
let w2 = $( Re_staged.pcre ~warm:64 "^[a-z]+-[0-9]{2,4}$" )
let w2s = $( Re_staged.pcre ~warm:3 "^[a-z]+-[0-9]{2,4}$" )
let w3 = $( Re_staged.pcre ~warm:64 "(foo|bar)*baz" )
let w4 = $( Re_staged.pcre ~warm:64 "([a-c]+)([x-z]*)" )
let w4s = $( Re_staged.pcre ~warm:2 "([a-c]+)([x-z]*)" )
let w5 = $( Re_staged.pcre ~warm:64 "a.c" )

let () =
  check "w1" w1 "a+(b|c)" ["aab"; "ac"; "xyz"; "aaa"; ""; "abcabc"; "xxacx"];
  check "w1s" w1s "a+(b|c)" ["aab"; "ac"; "xyz"; "aaa"; ""; "abcabc"; "xxacx"];
  check "w2" w2 "^[a-z]+-[0-9]{2,4}$" ["abc-12"; "abc-12345"; "x-999"; "X-99"; "-12"; "abc-"];
  check "w2s" w2s "^[a-z]+-[0-9]{2,4}$" ["abc-12"; "abc-12345"; "x-999"; "X-99"; "-12"; "abc-"];
  check "w3" w3 "(foo|bar)*baz" ["baz"; "foobaz"; "barfoobaz"; "foobar"; "bazbaz"];
  check "w4" w4 "([a-c]+)([x-z]*)" ["abcxyz"; "aax"; "zz"; ""; "cby"];
  check "w4s" w4s "([a-c]+)([x-z]*)" ["abcxyz"; "aax"; "zz"; ""; "cby"];
  check "w5" w5 "a.c" ["abc"; "a-c"; "ac"; "abbc"];
  print_endline "re.staged milestone-B warmed battery: all ok"

let () =
  check "p1" f1 "a+(b|c)" ["aab"; "ac"; "xyz"; "aaa"; ""; "abcabc"; "xxacx"];
  check "p2" f2 "^[a-z]+-[0-9]{2,4}$" ["abc-12"; "abc-12345"; "x-999"; "X-99"; "-12"; "abc-"];
  check "p3" f3 "(foo|bar)*baz" ["baz"; "foobaz"; "barfoobaz"; "foobar"; "bazbaz"];
  check "p4" f4 "([a-c]+)([x-z]*)" ["abcxyz"; "aax"; "zz"; ""; "cby"];
  check "p5" f5 "a.c" ["abc"; "a-c"; "ac"; "abbc"];
    let rt6 = Re.compile (Re.Posix.re "[[:alpha:]]+[[:digit:]]*") in
  List.iter (fun s -> assert (Re.execp f6 s = Re.execp rt6 s))
    ["abc123"; "abc"; "123"; ""; "a1b2"];
    assert (Re.execp f1 "zzzaaczzz");
  assert (not (Re.execp f2 "ABC-12"));
  print_endline "re.staged milestone-A battery: all ok"
