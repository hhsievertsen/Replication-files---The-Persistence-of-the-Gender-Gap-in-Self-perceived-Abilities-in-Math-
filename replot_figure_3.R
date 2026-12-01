# Redraw Figure 3 from the SAVED bootstrap results - no re-estimation.
suppressMessages({library(tidyverse); library(patchwork)})
setwd("/home/hhs/github/project-w5-gender-gap-in-confidence-in-math")
path_out <- "output"
load("data/df_results_figure_3.Rdata")           # provides `results`
src <- readLines("scripts/create_figure_3.R", warn = FALSE)
a <- grep("plot <- list\\(data = results\\)", src)[1]
b <- grep("^\\s*\\)\\s*$", src); b <- b[b > grep("ggsave\\(paste0\\(path_out", src)[1]][1]
cat("replaying script lines", a, "to", b, "\n")
eval(parse(text = paste(src[a:b], collapse = "\n")))
cat("DONE\n")
