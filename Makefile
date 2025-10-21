# Makefile for OCaml sh parser

OCAMLC = ocamlc
OCAMLLEX = ocamllex
OCAMLYACC = ocamlyacc -v
OCAMLMKTOP = ocamlmktop
OCAMLOPTS =

FILES = syntax.cmo util.cmo grammar.cmo scanner.cmo unparse.cmo abstract.cmo \
        gnuopts.cmo simple.cmo sigparse.cmo siglex.cmo sigcheck.cmo
LIBS = str.cma unix.cma
.PHONY: clean all

all: test

clean:
	$(RM) test *.cmo *.cmi scanner.ml grammar.ml grammar.mli grammar.output


%.cmo: %.ml
	$(OCAMLC) -c $(OCMALOPTS) $<

%.cmi: %.mli
	$(OCAMLC) -c $(OCMALOPTS) $<

%.cmi: %.ml
	$(OCAMLC) -c $(OCMALOPTS) $<


test: $(FILES) test.cmo
	$(OCAMLMKTOP) -o test $(LIBS) $^

test.cmo: test.ml grammar.cmi scanner.cmi simple.cmi sigparse.cmi siglex.cmi
	$(OCAMLC) -c $(OCMALOPTS) $<


scanner.ml: scanner.mll
	$(OCAMLLEX) $(OCAMLOPTS) $<


grammar.ml: grammar.mly
	$(OCAMLYACC) $(OCAMLOPTS) $<

grammar.mli: grammar.mly
	$(OCAMLYACC) $(OCAMLOPTS) $<


scanner.cmi: scanner.ml util.cmi grammar.cmi
	$(OCAMLC) -c $(OCAMLOPTS) $<

grammar.cmi: grammar.mli syntax.cmi
	$(OCAMLC) -c $(OCAMLOPTS) $<

util.cmi: util.mli syntax.cmi grammar.cmi
	$(OCAMLC) -c $(OCAMLOPTS) $<


scanner.cmo: scanner.ml util.cmi grammar.cmi scanner.cmi
	$(OCAMLC) -c $(OCAMLOPTS) $<

grammar.cmo: grammar.ml syntax.cmi util.cmi grammar.cmi
	$(OCAMLC) -c $(OCAMLOPTS) $<

util.cmo: util.ml syntax.cmi util.cmi
	$(OCAMLC) -c $(OCAMLOPTS) $<


unparse.cmo: unparse.ml syntax.cmi
	$(OCAMLC) -c $(OCAMLOPTS) $<

abstract.cmo: abstract.ml syntax.cmi util.cmi
	$(OCAMLC) -c $(OCAMLOPTS) $<

gnuopts.cmo: gnuopts.ml abstract.cmi
	$(OCAMLC) -c $(OCAMLOPTS) $<

simple.cmo: simple.ml syntax.cmi unparse.cmi abstract.cmi gnuopts.cmi
	$(OCAMLC) -c $(OCAMLOPTS) $<

sigcheck.cmo: sigcheck.ml abstract.cmi gnuopts.cmi sigparse.cmi siglex.cmi
	$(OCAMLC) -c $(OCAMLOPTS) -rectypes $<


siglex.ml: siglex.mll
	$(OCAMLLEX) $(OCAMLOPTS) $<

sigparse.ml: sigparse.mly
	$(OCAMLYACC) $(OCAMLOPTS) $<

sigparse.mli: sigparse.mly
	$(OCAMLYACC) $(OCAMLOPTS) $<

siglex.cmo: siglex.ml sigparse.cmi
	$(OCAMLC) -c $(OCAMLOPTS) $<

sigparse.cmi: sigparse.mli abstract.cmi
	$(OCAMLC) -c $(OCAMLOPTS) $<

sigparse.cmo: sigparse.ml abstract.cmi sigparse.cmi
	$(OCAMLC) -c $(OCAMLOPTS) $<
