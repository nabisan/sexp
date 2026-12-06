open Sexplib0
open Sexplib0.Sexp_conv

let hex s =
  let b = Buffer.create (2 * String.length s) in
  String.iter (fun c -> Buffer.add_string b (Printf.sprintf "%02x" (Char.code c))) s;
  Buffer.contents b

let rec enc b = function
  | Sexp.Atom a ->
    Printf.bprintf b "A%d:" (String.length a);
    Buffer.add_string b a
  | Sexp.List l ->
    Printf.bprintf b "L%d:" (List.length l);
    List.iter (enc b) l

let tree s =
  let b = Buffer.create 64 in
  enc b s;
  hex (Buffer.contents b)

let pick a = a.(Random.int (Array.length a))

let words =
  [| "a"; "foo"; "bar-baz"; "x1"; "12"; "-3.5"; "#"; "|"; "#a"; "a#"; "a|"; "|a"; "#|"
   ; "|#"; "a#|b"; "a|#b"; "##"; "||"; ""; " "; "a b"; "\""; "\\"; "("; ")"; ";"; "\n"
   ; "a\nb"; "a\n"; "\na"; "\n\n"; "line1\nline2\nline3"; "x \"q\"\nnext\\"; "\t"; "\r"
   ; "\b"; "\x00"; "\x7f"; "\x80"; "\xff"; "caf\xc3\xa9"; "'"; "a'b"
   ; "very-long-atom-that-takes-up-a-good-part-of-the-line-width-on-its-own-ok"
   ; "true"; "false"; "none"; "some" |]

let atom () =
  match Random.int 5 with
  | 0 | 1 -> pick words
  | 2 -> String.init (Random.int 12) (fun _ -> Char.chr (Random.int 256))
  | 3 ->
    String.init (1 + Random.int 40) (fun _ -> "abcdefghij-_.:0123456789".[Random.int 24])
  | _ -> String.concat "\n" (List.init (1 + Random.int 3) (fun _ -> pick words))

let budget = ref 0

let rec grow depth =
  decr budget;
  if depth = 0 || !budget <= 0 || Random.int 3 = 0
  then Sexp.Atom (atom ())
  else (
    let n = Random.int (if Random.bool () then 4 else 14) in
    Sexp.List (List.init n (fun _ -> grow (depth - 1))))

let gen depth =
  budget := 4 + Random.int 40;
  grow depth

let print s =
  Printf.printf
    "print %s %s %s %s %s %s\n"
    (tree s)
    (hex (Sexp.to_string_mach s))
    (hex (Sexp.to_string_hum s))
    (hex (Sexp.to_string_hum ~indent:0 s))
    (hex (Sexp.to_string_hum ~indent:2 s))
    (hex (Sexp.to_string_hum ~indent:5 s))

let parse input =
  let line mode r =
    match r with
    | Ok l -> Printf.printf "parse %s %s ok %s\n" mode (hex input) (tree (Sexp.List l))
    | Error e ->
      let p = Parsexp.Parse_error.position e in
      Printf.printf
        "parse %s %s err %d %d %d %s\n"
        mode
        (hex input)
        p.line
        p.col
        p.offset
        (hex (Parsexp.Parse_error.message e))
  in
  line "S" (Result.map (fun s -> [ s ]) (Parsexp.Single.parse_string input));
  line "M" (Parsexp.Many.parse_string input)

let corpus =
  [ ""; " "; "a"; "a b"; "()"; "(a"; "a)"; ")"; "(()"; "(a (b c) d)"; "\"\""; "\"a"; "\"a\\"
  ; "\"\\n\\t\\r\\b\\\\\\\"\\'\""; "\"\\q\""; "\"\\x41\""; "\"\\x4\""; "\"\\xg1\""; "\"\\065\""
  ; "\"\\255\""; "\"\\256\""; "\"\\999\""; "\"\\06\""; "\"\\0a5\""; "\"a\\\n   b\""
  ; "\"a\\\n\t \tb\""; "\"a\\\r\n  b\""; "\"a\\\rb\""; "\"a\\\r\""; "\"a\nb\""; "\"a\r\nb\""
  ; "a\r\nb"; "a\rb"; "a\r"; "\r"; "\r\n"; "; comment\na"; "a ; c"; ";"; "; c\r\nx"; "; c\rx"
  ; "#;a b"; "#;"; "#; a"; "#;(a b) c"; "(#;a)"; "(a #;)"; "#;#;a b c"; "#; #; a b"; "(#;(a) b)"
  ; "#|c|#a"; "#|c"; "#|a|#|#"; "#|#|a|#|#b"; "#|#|a|#b"; "#|\"|#\"|#x"; "#|\"\\\"|#\"|#x"
  ; "#|\"\\x4|#\"|#"; "#|\"\\999\"|#"; "#|\"\\9\"|#"; "#|\"\\\n  \"|#y"; "#|\"\\\r \"|#y"
  ; "#|\"a"; "#| |#"; "#||#"; "#|||#"; "#|#|#"; "a#b"; "a|b"; "a#|b"; "a|#b"; "|#"; "#|"
  ; "#"; "##"; "#a"; "a#"; "|"; "||"; "|a"; "a|"; "#(a)"; "a(b)"; "a\"b\""; "\"a\"b"
  ; "\"a\"\"b\""; "a;b"; "a#;b"; "(a)(b)"; "a b c"; "\x0bx"; "\x0cx"; "a\x0cb"; "\x00"
  ; "\xff"; "(((a)))"; "((((("; ")))))"; "a\n\n\nb)"; "\n\n  \"abc"; "x\n  #|"
  ; "(\n  a\n  b\r\n)" ]

let edit s =
  let alphabet = "()\";#|\\ \n\r\tax09" in
  let n = String.length s in
  let i = if n = 0 then 0 else Random.int (n + 1) in
  let c = String.make 1 alphabet.[Random.int (String.length alphabet)] in
  match Random.int 3 with
  | 0 -> String.sub s 0 i ^ c ^ String.sub s i (n - i)
  | 1 when i < n -> String.sub s 0 i ^ String.sub s (i + 1) (n - i - 1)
  | _ when i < n -> String.sub s 0 i ^ c ^ String.sub s (i + 1) (n - i - 1)
  | _ -> s ^ c

let rec edits k s = if k = 0 then s else edits (k - 1) (edit s)

let random_text () =
  let alphabet = "()\";#|\\ \n\r\tax09" in
  String.init (Random.int 16) (fun _ -> alphabet.[Random.int (String.length alphabet)])

let conv name of_sexp sexp_of s =
  match of_sexp s with
  | v -> Printf.printf "conv %s %s ok %s\n" name (tree s) (tree (sexp_of v))
  | exception exn ->
    Printf.printf
      "conv %s %s err %s\n"
      name
      (tree s)
      (hex (Sexp.to_string_hum ~indent:2 (sexp_of_exn exn)))

let int_atom () =
  let sign = pick [| ""; ""; "-"; "+"; "--" |] in
  let prefix = pick [| ""; ""; ""; "0x"; "0X"; "0o"; "0b"; "0u"; "0"; "x" |] in
  let digits = "0123456789abcdefABCDEF_" in
  let body =
    String.init
      (Random.int (if Random.bool () then 4 else 22))
      (fun _ -> digits.[Random.int (if Random.bool () then 10 else 23)])
  in
  sign ^ prefix ^ body

let int_edges =
  [ "0"; "-0"; "+0"; "1_000"; "_1"; "1_"; "0x"; "0x_1"; "0xffffffff"; "0x7fffffff"
  ; "0x80000000"; "0x100000000"; "2147483647"; "2147483648"; "-2147483648"; "-2147483649"
  ; "0u4294967295"; "0u4294967296"; "4294967295"; "9223372036854775807"
  ; "9223372036854775808"; "-9223372036854775808"; "-9223372036854775809"
  ; "0x7fffffffffffffff"; "0x8000000000000000"; "0xffffffffffffffff"; "0x10000000000000000"
  ; "-0x8000000000000000"; "-0xffffffffffffffff"; "0u18446744073709551615"
  ; "0u18446744073709551616"; "-0u1"; "0b1111"; "0o777"; "0o8"; "0b2"; "1e3"; " 1"; "1 " ]

let float_atom () =
  match Random.int 4 with
  | 0 -> Printf.sprintf "%.17g" (Int64.float_of_bits (Random.int64 Int64.max_int))
  | 1 -> Printf.sprintf "%g" (Random.float 1000.)
  | 2 -> Printf.sprintf "%h" (Random.float 1e10)
  | _ ->
    let s = "0123456789.eE+-_xXpPa" in
    String.init (1 + Random.int 10) (fun _ -> s.[Random.int (String.length s)])

let float_edges =
  [ "0"; "-0"; "1."; ".5"; "1e5"; "1E-5"; "1e"; "e1"; "1_0.5"; " 1.5"; "1.5 "; "inf"; "-inf"
  ; "infinity"; "INF"; "nan"; "NAN"; "-nan"; "0x1p3"; "0x1.8p1"; "0x.8"; "0x"; "0x1p"
  ; "0x1p+"; "-0x1p-1074"; "0x1p-1075"; "0x1.fffffffffffff8p1023"; "1e400"; "-1e400"
  ; "1e-400"; "4.9e-324"; "2.2250738585072014e-308"; "0.1"; "123456789012345678" ]

let floats () =
  let show x =
    Printf.printf "float %016Lx %s\n" (Int64.bits_of_float x) (hex (sexp_of_float x |> function
      | Sexp.Atom a -> a
      | Sexp.List _ -> assert false))
  in
  List.iter
    show
    [ 0.; -0.; 1.; -1.; 0.1; 0.2; 0.3; 1e15; 1e16; 1e17; 1e-4; 1e-5; 123456.; 1234567.
    ; 3.14; 1. /. 3.; 2. /. 3.; 5e-324; Float.max_float; Float.min_float; Float.infinity
    ; Float.neg_infinity; Float.nan; 100.; 1e21; 1e22; 9007199254740993.; 0.5; 1.5e300 ];
  for _ = 1 to 3000 do
    show (Int64.float_of_bits (Random.int64 Int64.max_int));
    show (Int64.float_of_bits (Int64.neg (Random.int64 Int64.max_int)));
    show (Float.of_int (Random.int 1_000_000) /. Float.of_int (1 + Random.int 1000))
  done

type side =
  | Buy
  | Sell
[@@deriving sexp]

type fill =
  { px : int64
  ; qty : int64 [@default 1L]
  ; venue : string
  ; side : side
  ; tags : string list [@sexp.list]
  ; note : string option [@sexp.option]
  ; urgent : bool [@sexp.bool]
  ; extra : int64 list [@sexp.omit_nil]
  }
[@@deriving sexp]

type loose =
  { a : int64
  ; b : int64
  }
[@@deriving sexp] [@@allow_extra_fields]

type event =
  | Trade of int64 * string
  | Cancel of
      { id : int64
      ; why : string option [@sexp.option]
      }
  | Heartbeat
  | Batch of event list
[@@deriving sexp]

type price = int64 [@@deriving sexp]
type pair = int64 * string [@@deriving sexp]


let derive name of_sexp sexp_of s =
  match of_sexp s with
  | v -> Printf.printf "derive %s %s ok %s\n" name (tree s) (tree (sexp_of v))
  | exception exn ->
    Printf.printf
      "derive %s %s err %s\n"
      name
      (tree s)
      (hex (Sexp.to_string_hum ~indent:2 (sexp_of_exn exn)))

let field_value name =
  let open Sexp in
  let int () = Atom (pick [| "1"; "2"; "-7"; "x"; "0x10" |]) in
  match name with
  | "px" | "qty" | "a" | "b" | "id" -> int ()
  | "venue" | "note" | "why" -> pick [| Atom "XNAS"; Atom "a b"; List [] |]
  | "side" -> pick [| Atom "Buy"; Atom "sell"; Atom "bad"; List [ Atom "Buy" ] |]
  | "tags" -> pick [| List [ Atom "a"; Atom "b" ]; List []; Atom "x" |]
  | "extra" -> pick [| List [ Atom "1"; Atom "2" ]; List []; Atom "x"; List [ Atom "y" ] |]
  | _ -> int ()

let field_sexp name =
  let open Sexp in
  match Random.int 12 with
  | 0 -> List [ Atom name ]
  | 1 -> List [ Atom name; field_value name; field_value name ]
  | 2 -> Atom name
  | 3 -> List [ List [ Atom name ]; field_value name ]
  | 4 -> List []
  | _ when name = "urgent" -> pick [| List [ Atom name ]; List [ Atom name; Atom "true" ] |]
  | _ -> List [ Atom name; field_value name ]

let shuffle l =
  let a = Array.of_list l in
  for i = Array.length a - 1 downto 1 do
    let j = Random.int (i + 1) in
    let t = a.(i) in
    a.(i) <- a.(j);
    a.(j) <- t
  done;
  Array.to_list a

let record_input names =
  let pool = names @ [ "bogus"; "zzz" ] in
  let chosen =
    match Random.int 3 with
    | 0 -> List.filter (fun n -> List.mem n names && Random.int 5 > 0) pool
    | 1 -> shuffle (List.filter (fun _ -> Random.int 3 > 0) pool)
    | _ -> List.init (Random.int 10) (fun _ -> pick (Array.of_list pool))
  in
  let good n =
    let open Sexp in
    if n = "urgent" then List [ Atom n ] else List [ Atom n; field_value n ]
  in
  Sexp.List (List.map (fun n -> if Random.int 6 = 0 then field_sexp n else good n) chosen)

let fill_names = [ "px"; "qty"; "venue"; "side"; "tags"; "note"; "urgent"; "extra" ]

let derives () =
  let fill = derive "fill" fill_of_sexp sexp_of_fill in
  let loose = derive "loose" loose_of_sexp sexp_of_loose in
  let side = derive "side" side_of_sexp sexp_of_side in
  let event = derive "event" event_of_sexp sexp_of_event in
  let price = derive "price" price_of_sexp sexp_of_price in
  let pair = derive "pair" pair_of_sexp sexp_of_pair in
  let open Sexp in
  List.iter
    side
    [ Atom "Buy"; Atom "buy"; Atom "Sell"; Atom "sell"; Atom "BUY"; Atom "b"; Atom ""
    ; List [ Atom "Buy" ]; List []; List [ List [] ]; List [ Atom "Buy"; Atom "x" ] ];
  List.iter
    event
    [ List [ Atom "Trade"; Atom "1"; Atom "a" ]; List [ Atom "trade"; Atom "1"; Atom "a" ]
    ; List [ Atom "Trade"; Atom "1" ]; List [ Atom "Trade" ]; Atom "Trade"; Atom "Heartbeat"
    ; Atom "heartbeat"; List [ Atom "Heartbeat" ]; List [ Atom "Heartbeat"; Atom "x" ]
    ; List [ Atom "Cancel"; List [ Atom "id"; Atom "3" ] ]
    ; List [ Atom "Cancel"; List [ Atom "id"; Atom "3" ]; List [ Atom "why"; Atom "w" ] ]
    ; List [ Atom "Cancel"; List [ Atom "why"; Atom "w" ] ]; List [ Atom "Cancel" ]
    ; Atom "Cancel"; List [ Atom "Cancel"; List [ Atom "id"; Atom "x" ] ]
    ; List [ Atom "Cancel"; List [ Atom "id"; Atom "3" ]; List [ Atom "id"; Atom "4" ] ]
    ; List [ Atom "Cancel"; Atom "id" ]
    ; List [ Atom "Batch"; List [ Atom "Heartbeat"; List [ Atom "Trade"; Atom "2"; Atom "b" ] ] ]
    ; List [ Atom "Batch"; Atom "x" ]; List [ Atom "Batch" ]; List [ Atom "Nope" ]; Atom "Nope"
    ; List []; List [ List [ Atom "Trade" ] ]; Atom "" ];
  List.iter
    price
    [ Atom "5"; Atom "x"; List [] ];
  List.iter
    pair
    [ List [ Atom "1"; Atom "a" ]; List [ Atom "1" ]; Atom "x"; List [ Atom "x"; Atom "a" ]
    ; List [ Atom "1"; List [] ]; List [ Atom "1"; Atom "a"; Atom "b" ] ];
  List.iter loose [ List [ List [ Atom "a"; Atom "1" ]; List [ Atom "b"; Atom "2" ] ]; Atom "a" ];
  fill (Atom "x");
  fill (List []);
  for _ = 1 to 1500 do
    fill (record_input fill_names);
    loose (record_input [ "a"; "b" ])
  done;
  for _ = 1 to 300 do
    event (List [ Atom "Cancel" ] |> function
      | List l -> List (l @ (match record_input [ "id"; "why" ] with
        | List x -> x
        | Atom _ -> []))
      | Atom _ -> assert false)
  done

let () =
  Random.init 20261206;
  let trees = List.init 2000 (fun i -> gen (1 + (i mod 6))) in
  List.iter print trees;
  List.iter parse corpus;
  List.iter
    (fun s ->
      let text = if Random.bool () then Sexp.to_string_mach s else Sexp.to_string_hum s in
      parse text;
      parse (edits (1 + Random.int 3) text))
    trees;
  for _ = 1 to 6000 do
    parse (random_text ())
  done;
  let ints = int_edges @ List.init 2000 (fun _ -> int_atom ()) in
  let lists = List.init 100 (fun i -> gen (1 + (i mod 3))) in
  let open Sexp in
  List.iter
    (fun a ->
      let s = Atom a in
      conv "int64" int64_of_sexp sexp_of_int64 s;
      conv "int32" int32_of_sexp sexp_of_int32 s;
      conv "nativeint" nativeint_of_sexp sexp_of_nativeint s)
    ints;
  List.iter
    (fun a -> conv "float" float_of_sexp sexp_of_float (Atom a))
    (float_edges @ List.init 4000 (fun _ -> float_atom ()));
  floats ();
  let shapes =
    [ List []; List [ Atom "1" ]; List [ Atom "1"; Atom "a" ]; List [ Atom "1"; Atom "2"; Atom "3" ]
    ; List [ Atom "some"; Atom "4" ]; List [ Atom "Some"; Atom "4" ]; Atom "none"; Atom "None"
    ; Atom "some"; List [ Atom "x" ]; List [ List [] ]; Atom "true"; Atom "True"; Atom "false"
    ; Atom "False"; Atom "TRUE"; Atom "x"; Atom ""; Atom "ab"; Atom "\xff"
    ; List [ Atom "1"; Atom "x" ]; List [ Atom "x"; Atom "y"; Atom "z" ] ]
    @ lists
  in
  List.iter
    (fun s ->
      conv "bool" bool_of_sexp sexp_of_bool s;
      conv "unit" unit_of_sexp sexp_of_unit s;
      conv "bytes" bytes_of_sexp sexp_of_bytes s;
      conv "option" (option_of_sexp int64_of_sexp) (sexp_of_option sexp_of_int64) s;
      conv "pair" (Sexp_conv.pair_of_sexp int64_of_sexp bytes_of_sexp) (Sexp_conv.sexp_of_pair sexp_of_int64 sexp_of_bytes) s;
      conv
        "triple"
        (triple_of_sexp int64_of_sexp int64_of_sexp int64_of_sexp)
        (sexp_of_triple sexp_of_int64 sexp_of_int64 sexp_of_int64)
        s;
      conv "list" (list_of_sexp int64_of_sexp) (sexp_of_list sexp_of_int64) s;
      conv "char" char_of_sexp sexp_of_char s)
    shapes;
  derives ()
