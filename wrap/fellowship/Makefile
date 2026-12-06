# Florent Kirchner			-- LogiCal
# Makefile
# Modifications Copyright (C) 2025-2026 Max Rapp
# The modifications are licensed under GPL-3.0-only. This combined file is
# distributed under GPL-3.0-only as permitted by CeCILL v2.0 Article 5.3.4;
# the original CeCILL notice and terms remain applicable to the original work.


# Variable definition

RESULT=fsp
SOURCES= core.ml machine.ml interpreter.ml interpreter_proof_terms.ml print.ml tactics.ml instructions.ml help.ml parser.mly lexer.mll main.ml 
LIBS=unix
TRASH=parser.output

# The default build is native code (ocamlopt) wherever a native compiler is
# found, bytecode otherwise (tasks.org, aida-fsp-native-build).  It has to be
# the first target, before OCamlMakefile's, to be the default.
OCAMLOPT_FOUND := $(shell command -v ocamlopt 2>/dev/null)

default:
ifneq ($(OCAMLOPT_FOUND),)
	@$(MAKE) native-code
else
	@echo "ocamlopt not found: building fsp as bytecode, which is several times slower (README.md)"
	@$(MAKE) byte-code
endif

-include OCamlMakefile

tests:
	@ (cd tests && for i in `find . -name "*.fsp" | sort`; do ../fsp -c $$i > $$i.out 2>&1 && echo "$$i: OK" || echo "$$i: ERROR"; done)

cleantests:
	(cd tests && rm -f *.v *.pvs *.out *.nl)

man: 
	(cd documentation && make)

cleanman:
	(cd documentation && make clean)

.PHONY: default tests cleantests
