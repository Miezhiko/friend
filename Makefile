GHC ?= ghc
BUILD_DIR ?= dist
SOURCES := $(wildcard src/*.hs src/Friend/*.hs)
PACKAGES := aeson async bytestring directory filepath haskeline network network-uri optparse-applicative process text time
EXTENSIONS := LambdaCase OverloadedStrings ScopedTypeVariables UnicodeSyntax

.PHONY: all format
all: $(BUILD_DIR)/friend

$(BUILD_DIR)/friend: $(SOURCES) Makefile
	mkdir -p $(BUILD_DIR)
	$(GHC) --make -Wall -O2 -threaded -hide-all-packages -package base \
	  $(addprefix -package ,$(PACKAGES)) $(addprefix -X,$(EXTENSIONS)) \
	  -isrc -outputdir $(BUILD_DIR) -o $@ src/Main.hs

format:
	stylish-haskell -i $(SOURCES)
