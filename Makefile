APP = OFLAT
VERSION = 1.3
COMP = ocamlc
SRCDIR = src
APPDIR = $(APP)
OUTFILE = $(APP)
FLAGS = -w -8
PACKAGES = js_of_ocaml,js_of_ocaml-ppx,js_of_ocaml-lwt,js_of_ocaml-tyxml
OCAMLFLAT_BASE = ../OCamlFlat
OCAMLFLAT_LIB_DIR = $(OCAMLFLAT_BASE)/lib
OCAMLFLAT_LIB = OCamlFlat
OFLATFILES = 	Lang.ml JS.ml Graphics.ml Listeners.ml Cytoscape.ml \
        FiniteAutomatonGraphics.ml RegularExpressionGraphics.ml \
        ContextFreeGrammarBasicGraphics.ml ContextFreeGrammarLL1Graphics.ml	\
		ContextFreeGrammarLRGraphics.ml ContextFreeGrammarGraphics.ml	\
		StateVariables.ml HtmlPageClient.ml \
        Controller.ml Calling.ml Start.ml

OS = $(shell uname -s)
ifeq ($(OS),Linux)
	OPEN = "xdg-open"
else
	OPEN = "open"
endif

$(APPDIR)/$(OUTFILE).js: $(SRCDIR)/$(OCAMLFLAT_LIB).cmo $(addprefix src/, $(OFLATFILES))
	cd $(SRCDIR) &&															\
	ocamlfind $(COMP) $(FLAGS) -I $(SRCDIR) -package $(PACKAGES) -linkpkg	\
			-o $(OUTFILE).byte $(OCAMLFLAT_LIB).cmo $(OFLATFILES)
	js_of_ocaml $(APPDIR)/GraphLibrary.js $(SRCDIR)/$(OUTFILE).byte -o $(APPDIR)/$(OUTFILE).js

$(SRCDIR)/$(OCAMLFLAT_LIB).cmo: $(SRCDIR)/$(OCAMLFLAT_LIB).ml
	$(COMP) $(FLAGS) -c $(SRCDIR)/$(OCAMLFLAT_LIB).ml

$(SRCDIR)/$(OCAMLFLAT_LIB).ml : $(OCAMLFLAT_BASE)
	cd $(OCAMLFLAT_BASE) ; $(MAKE)
	cp $(OCAMLFLAT_LIB_DIR)/$(OCAMLFLAT_LIB).ml $(SRCDIR)

.PHONY: run
run: $(APPDIR)/$(OUTFILE).js
	cd $(APPDIR) && $(OPEN) index.html &

.PHONY: runl
runl: $(APPDIR)/$(OUTFILE).js
	cd $(APPDIR) && $(OPEN) "file://"`pwd`"/index.html?logging2"

.PHONY: edit
edit:
	geany OFLAT.geany src/*.ml &

.PHONY: git0
git0:
	git fetch
	git status

.PHONY: git1
git1:
	git fetch
	git diff

.PHONY: git2
git2:
	git fetch
	git add src/*.ml OFLAT/* Makefile OFLAT.geany
	git status

.PHONY: git3
git3:
	git fetch
	git commit
	git status

.PHONY: git4
git4:
	git push origin master

.PHONY: gitp
gitp:
	git pull

.PHONY: update
update:
	cp -a $(APP)/* ~/www/z-MISC/factor/OFLAT

.PHONY: clean
clean:
	cd $(SRCDIR); rm -f *.cmi *.cmo *.byte
	rm -f $(APPDIR)/$(OUTFILE).js

.PHONY: cleanfull
cleanfull: clean
	rm -f $(SRCDIR)/$(OCAMLFLAT_LIB).ml
