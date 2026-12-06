## Release v0.1.0

- Initial release: `Sexp` with byte atoms. `to_string_mach`, `to_string_hum`;
  streaming `Parser` (single and many) with line, column and offset errors;
  `SexpOf` / `OfSexp` for std types; `#[derive(SexpOf, OfSexp)]` with
  `default`, `option`, `list`, `bool`, `omit_nil`, `rename` and
  `allow_extra_fields`; `BinIo` bounded to depth 512 on read.
