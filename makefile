default: install

document:
	R -s -e "devtools::document()"

check: document
	R -s -e "devtools::check(document = FALSE)"

install: check
	R -s -e "devtools::install()"

.PHONY: site
site: document
	publico -clean -in site -out docs
