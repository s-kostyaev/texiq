.PHONY: build test fmt smoke check

build:
	dune build

test:
	dune runtest

fmt:
	dune fmt

smoke: build
	scripts/smoke_test.sh _build/default/bin/main.exe

check: build test smoke
	dune fmt --preview
	git diff --check
