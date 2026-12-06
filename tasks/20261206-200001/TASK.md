# Sexp core, parser, printers, derive

- STATUS: CLOSED
- PRIORITY: 90
- TAGS: release

0.1.0. Sexp::{Atom(Vec<u8>), List}; to_string_mach / to_string_hum with the
Format margin-78 layout; parsexp automaton (Single and Many, chunked feed,
line/col/offset errors); SexpOf/OfSexp for std types with sexplib0 messages;
#[derive(SexpOf, OfSexp)] with Sexp_conv_record semantics, including the
right-to-left conversion order of fast-path fields; bin_prot BinIo with shape
key Sexplib0.Sexp.t, depth 512 on read.

Verified byte for byte against the reference in tests/golden.txt: 2000 print
trees x 5 layouts, 20204 parse cases (also split at offsets), 11127
conversions, 9029 floats, 3349 derive cases. 22/25 hand mutants killed, 3
equivalent. M4, 6.6 MB of order records, Rust vs reference: parse_many 63.6 vs
37.1 MB/s, to_string_mach 175-188 vs 177 MB/s, to_string_hum 38.3 vs 29.5 MB/s,
record of_sexp 187 vs 134 ns, record sexp_of 787 vs 589 ns.
