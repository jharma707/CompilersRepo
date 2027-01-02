COMPILER := compiler
VM       := vm

.PHONY: compile
compile:
	cabal --project-dir=$(COMPILER) run $(COMPILER)

.PHONY: run
run:
	cargo run --manifest-path ./$(VM)/Cargo.toml -- main.letc
