# Build the paper: figures first, then the PDF.
#
#   make         # figures, then PDF
#   make pdf     # PDF only
#
# The source is paper/rj_submit/predictset.Rmd. paper/rj is an old draft.

RSCRIPT ?= Rscript
PANDOC_DIR ?= /Applications/quarto/bin/tools

.PHONY: all figures pdf

all: figures pdf

figures:
	RSTUDIO_PANDOC=$(PANDOC_DIR) $(RSCRIPT) paper/make_figures.R
	cp -f paper/figures/*.pdf paper/rj_submit/figures/

pdf:
	cd paper/rj_submit && RSTUDIO_PANDOC=$(PANDOC_DIR) $(RSCRIPT) -e \
	  'rmarkdown::render("predictset.Rmd", quiet = TRUE)'
