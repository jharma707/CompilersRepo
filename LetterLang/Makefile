COMPILER := compiler
VM       := vm
OUT      := main.li

.PHONY: compile
compile:
	@mkdir -p $(dir $(OUT))
	cabal --project-dir=$(COMPILER) run -v0 $(COMPILER) > $(OUT)

.PHONY: run
run:
	cargo run --manifest-path ./$(VM)/Cargo.toml -- $(OUT)
