open Sexplib0
open Sexplib0.Sexp_conv

type side =
  | Buy
  | Sell
[@@deriving sexp]

type order =
  { id : int
  ; side : side
  ; px : float
  ; qty : int
  ; venue : string
  ; note : string option [@sexp.option]
  }
[@@deriving sexp]

let best f =
  let t = ref infinity in
  for _ = 1 to 7 do
    let s = Unix.gettimeofday () in
    f ();
    t := Float.min !t (Unix.gettimeofday () -. s)
  done;
  !t

let report name bytes t = Printf.printf "%-16s %8.1f MB/s\n" name (float bytes /. 1e6 /. t)

let () =
  let text = In_channel.with_open_bin Sys.argv.(1) In_channel.input_all in
  let sexps = Parsexp.Many.parse_string_exn text in
  report "parse_many" (String.length text)
    (best (fun () -> ignore (Sys.opaque_identity (Parsexp.Many.parse_string_exn text))));
  let total f = List.fold_left (fun n s -> n + String.length (f s)) 0 sexps in
  let each f () = List.iter (fun s -> ignore (Sys.opaque_identity (f s))) sexps in
  report "to_string_mach" (total Sexp.to_string_mach) (best (each Sexp.to_string_mach));
  report "to_string_hum" (total Sexp.to_string_hum) (best (each Sexp.to_string_hum));
  let n = float (List.length sexps) in
  let t = best (each order_of_sexp) in
  Printf.printf "%-16s %8.1f ns/record\n" "order_of_sexp" (t *. 1e9 /. n);
  let orders = List.map order_of_sexp sexps in
  let t = best (fun () -> List.iter (fun o -> ignore (Sys.opaque_identity (sexp_of_order o))) orders) in
  Printf.printf "%-16s %8.1f ns/record\n" "sexp_of_order" (t *. 1e9 /. n)
