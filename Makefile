.PHONY: build test fmt smoke lint-ast check

build:
	dune build

test:
	dune runtest

fmt:
	dune fmt

smoke: build
	scripts/smoke_test.sh _build/default/bin/main.exe

lint-ast:
	./scripts/ensure-ast-grep-grammars.sh --langs ocaml,ocamli
	ast-grep test --custom-languages allow --skip-snapshot-tests
	ast-grep scan --custom-languages allow --report-style medium lib bin

check: build test smoke
	dune fmt --preview
	git diff --check
