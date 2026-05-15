.PHONY: build run test example examples verify-examples report report-dvi clean-report check clean

build:
	cabal build

test:
	cabal test all

run:
	cabal run glushkov-dfa -- "(a|b)*abb"

example:
	cabal run -v0 glushkov-dfa -- "(a|b)*abb" > examples/abb.tex

examples:
	cabal run -v0 glushkov-dfa -- "(a|b)*abb" > examples/abb.tex
	cabal run -v0 glushkov-dfa -- --partial "a?b" > examples/optional-prefix-partial.tex
	cabal run -v0 glushkov-dfa -- "a(b|c)*" > examples/a-bc-star.tex
	cabal run -v0 glushkov-dfa -- "\\*" > examples/escaped-star.tex
	cabal run -v0 glushkov-dfa -- "(0|1)*01" > examples/binary-ends-01.tex
	cabal run -v0 glushkov-dfa -- "(a|b|c)(a|b|c|0|1)*" > examples/toy-identifier.tex
	cabal run -v0 glushkov-dfa -- "(\\+|-)?(0|1|2)+" > examples/signed-small-integer.tex
	cabal run -v0 glushkov-dfa -- "(0|1|2)+(.(0|1|2)+)?" > examples/decimal-small-number.tex
	cabal run -v0 glushkov-dfa -- "http(s)?" > examples/http-scheme.tex
	cabal run -v0 glushkov-dfa -- "(if|else|while)" > examples/keywords.tex

verify-examples: examples
	tmp=/tmp/glushkov-dfa-examples; \
	rm -rf "$$tmp"; \
	mkdir -p "$$tmp"; \
	for f in examples/*.tex; do \
		name=$$(basename "$$f" .tex); \
		pdflatex -interaction=nonstopmode -halt-on-error -output-directory "$$tmp" "$$PWD/$$f" > "$$tmp/$$name.log"; \
		test -s "$$tmp/$$name.pdf"; \
	done; \
	echo "Example PDFs were built in $$tmp"

report:
	cd report && pdflatex -interaction=nonstopmode -halt-on-error formal_report.tex
	cd report && pdflatex -interaction=nonstopmode -halt-on-error formal_report.tex
	cp report/formal_report.pdf ../formal_report.pdf

report-dvi:
	cd report && latex -interaction=nonstopmode -halt-on-error formal_report.tex
	cd report && latex -interaction=nonstopmode -halt-on-error formal_report.tex

clean-report:
	rm -f report/*.aux report/*.log report/*.out report/*.toc report/*.dvi report/*.fdb_latexmk report/*.fls

check: build test examples verify-examples report

clean: clean-report
	rm -rf dist-newstyle
