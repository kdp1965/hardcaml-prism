# hardcaml-prism: PRISM chromas in OCaml / Hardcaml, compiled straight to
# the STEW table (no yosys-prism in the loop).
#
#   make                     build the library, prismc and every chroma executable
#   make chromas             compile every DSL chroma into out/<name>.{tab,py,c,lst}
#   make equiv               compare out/*.py with the yosys-prism tables of the design repo
#   make verilog             compile every chromas/chroma_*.v of the design repo with the
#                            Verilog front end into vout/ and compare each with yosys-prism
#   make install             install the library, prismc and prism_table_equiv into the switch
#
#   ./_build/default/bin/prismc.exe chroma.v [tinyqv32.cfg] [outdir]   the Verilog front end
#
# The target description (the PRISM's shape and STEW layout) is the same
# tinyqv32.cfg yosys-prism reads; CFG points at it.

DESIGN  ?= $(HOME)/projects/tiny_tapeout/ihp-um-janestreet-prism-main
CFG     ?= $(DESIGN)/chromas/tinyqv32.cfg
OUT     ?= out
VOUT    ?= vout
CHROMAS := $(patsubst chromas/%.ml,%,$(wildcard chromas/*.ml))

OPAM_ENV = eval $$(opam env --switch=5.2.1 --set-switch)

all:
	$(OPAM_ENV) && dune build

chromas: all
	@mkdir -p $(OUT)
	@for c in $(CHROMAS); do ./_build/default/chromas/$$c.exe $(CFG) $(OUT) > /dev/null || exit 1; echo "compiled $$c"; done

# the yosys-prism table of the same chroma is the reference, when one exists
equiv: chromas
	@for c in $(CHROMAS); do \
	  ref=$(DESIGN)/chromas/output/chroma_$$c.py; \
	  if [ -f $$ref ]; then echo "== $$c"; python3 tools/table_equiv.py $(CFG) $(OUT)/chroma_$$c.py $$ref | tail -1; fi; \
	done

# the Verilog front end over the design repo's whole library: one line per
# chroma (lockstep result, equivalence to the yosys-prism table) and a total
verilog: all
	@mkdir -p $(VOUT)
	@ok=0; n=0; for v in $(DESIGN)/chromas/chroma_*.v; do \
	  c=$$(basename $$v .v); n=$$((n+1)); \
	  if ./_build/default/bin/prismc.exe $$v $(CFG) $(VOUT) > $(VOUT)/$$c.log 2>&1; then \
	    r=$$(python3 tools/table_equiv.py $(CFG) $(VOUT)/$$c.py $(DESIGN)/chromas/output/$$c.py | tail -1); \
	    l=$$(grep -o 'lockstep:.*' $(VOUT)/$$c.log | sed 's/lockstep: //'); \
	    printf '%-22s %-48s %s\n' $$c "$$l" "$$r"; [ "$$r" = EQUIVALENT ] && ok=$$((ok+1)); \
	  else printf '%-22s FAILED: %s\n' $$c "$$(grep -v '^WARNING' $(VOUT)/$$c.log | tail -1)"; fi; \
	done; echo "$$ok of $$n equivalent to yosys-prism"

# the library, prismc and the comparator (as prism_table_equiv) into the opam
# switch, for the design repo's chromas_hardcaml/ (its `make hardcaml` does this)
install: all
	$(OPAM_ENV) && dune build @install && dune install prism_chroma

clean:
	rm -rf _build $(OUT) $(VOUT)

.PHONY: all chromas equiv verilog install clean
