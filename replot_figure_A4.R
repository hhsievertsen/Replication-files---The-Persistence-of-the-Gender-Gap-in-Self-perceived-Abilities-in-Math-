# Redraw Figure A4 from the SAVED bootstrap results - no re-estimation.
suppressMessages({library(tidyverse); library(patchwork)})
setwd("/home/hhs/github/project-w5-gender-gap-in-confidence-in-math")
path_out <- "output"
load("data/df_results_figure_A4.Rdata")          # provides `results`
src <- readLines("scripts/appendix_figure_A4.R", warn = FALSE)
a <- grep("create_plot <- function", src)[1]
b <- grep("ggsave\\(paste0\\(path_out", src)[1]
b <- grep("^\\s*\\)\\s*$", src); b <- b[b > grep("ggsave\\(paste0\\(path_out", src)[1]][1]
cat("replaying A4 plotting block, lines", a, "to", b, "\n")
eval(parse(text = paste(src[a:b], collapse = "\n")))
cat("DONE\n")
