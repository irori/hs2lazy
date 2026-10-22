SRC = Lexer.hs ParserLib.hs Parser.hs Syntax.hs PPrint.hs Static.hs SCC.hs Map.hs \
	Type.hs PatComp.hs Compiler.hs Optimizer.hs Builtin.hs Rename.hs Derive.hs Main.hs

GHCFLAGS =
OPTFLAGS = -O
#PROFFLAGS = -prof -auto-all

all: hs2lazy examples

hs2lazy: $(SRC)
	ghc $(GHCFLAGS) $(OPTFLAGS) $(PROFFLAGS) -o $@ --make Main.hs

clean:
	rm -f *.o *.hi hs2lazy hs2lazy.exe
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
