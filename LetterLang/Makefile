SUBDIR := compiler
OUT    := byte_code/main.li

.PHONY: compile

compile:
	@mkdir -p $(dir $(OUT))
	cabal --project-dir=$(SUBDIR) run -v0 $(SUBDIR) > $(OUT)
