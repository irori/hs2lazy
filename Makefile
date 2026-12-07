MODULES = Lexer ParserLib Parser Syntax PPrint Static SCC Map \
	Type PatComp Compiler Optimizer Builtin Rename Derive Main
SRC = $(MODULES:%=src/%.hs)

GHCFLAGS =
OPTFLAGS = -O
#PROFFLAGS = -prof -auto-all

all: hs2lazy examples

hs2lazy: $(SRC)
	ghc $(GHCFLAGS) $(OPTFLAGS) $(PROFFLAGS) -isrc -outputdir build -o $@ --make src/Main.hs

clean:
	rm -f hs2lazy hs2lazy.exe
	rm -rf build
	rm -rf tests/out

examples: hs2lazy
	make -C examples

test: hs2lazy lazyk/lazyk
	tests/run_tests tests/*.hs

selfcompile: hs2lazy lazyk/lazyk
	mkdir -p tests/out
	cat examples/hs2lazy-prelude.hs $(SRC) > tests/out/self.hs
	./hs2lazy < tests/out/self.hs > tests/out/self1.lazy
	lazyk/lazyk -v1 tests/out/self1.lazy < tests/out/self.hs > tests/out/self2.lazy
	cmp tests/out/self1.lazy tests/out/self2.lazy

lazyk/lazyk: lazyk/lazyk.c lazyk/numlits.h
	$(MAKE) -C lazyk

.PHONY: all examples clean test selfcompile
