COMPILER := compiler
VM       := vm

.PHONY: compile
compile:
	cabal --project-dir=$(COMPILER) run -v0 $(COMPILER)

.PHONY: run
run:
	cargo run --manifest-path ./$(VM)/Cargo.toml -- main.li
