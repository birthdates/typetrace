.PHONY: build test demo serve clean

GHC      := ghc
GHCFLAGS := -Wall -Wno-unused-do-bind -isrc -O2
OUT_DIR  := bin
BIN      := $(OUT_DIR)/typetrace
TEST_BIN := $(OUT_DIR)/typetrace-test

build:
	@mkdir -p $(OUT_DIR)
	$(GHC) $(GHCFLAGS) -outputdir $(OUT_DIR)/obj app/Main.hs -o $(BIN)

test: build
	$(GHC) $(GHCFLAGS) -outputdir $(OUT_DIR)/test-obj test/Spec.hs -o $(TEST_BIN)
	./$(TEST_BIN)

demo: build
	@echo "=== TypeTrace Demo (examples/demo.tt) ==="
	./$(BIN) file examples/demo.tt
	@echo ""
	@echo "=== Full Algorithm W Trace for Let-Polymorphism ==="
	./$(BIN) trace "let id = \x -> x in (id 1, id True)"

serve: build
	node web/server.mjs

clean:
	rm -rf $(OUT_DIR) dist-newstyle typetrace
