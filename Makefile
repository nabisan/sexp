SWITCH ?= $(HOME)/Development/bonsai-webui

check:
	cargo fmt --check
	cargo clippy --workspace --all-targets -- -D warnings
	cargo test --workspace
	RUSTDOCFLAGS="-D warnings" cargo doc --workspace --no-deps

bench:
	cargo bench -p sexp --bench sexp -- $(CURDIR)/target/bench.sexp
	cd sexp/tests/ocaml && opam exec --switch=$(SWITCH) -- dune exec --root . ./bench.exe $(CURDIR)/target/bench.sexp

golden:
	cd sexp/tests/ocaml && opam exec --switch=$(SWITCH) -- dune exec --root . ./golden.exe > ../golden.txt

.PHONY: check bench golden
