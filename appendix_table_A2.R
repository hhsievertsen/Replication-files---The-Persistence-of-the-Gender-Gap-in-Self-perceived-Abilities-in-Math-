# Create Table A2 for the math-gender-confidence-gap project, last edited by HHS on November 18, 2026
rm(list = ls())

library("tidyverse")
library("fixest")
library("patchwork")
library("openxlsx")

library("tictoc")

## -- settings ---------------------------------------------------------------
set.seed(1909)


n_boot <- 500


# Start timer
tic(paste("Bootstrap with ", n_boot, " iterations:"))


# setwd() removed for portability - run with the repo root as working directory


if (!file.exists("data")) stop("run this from the repo root")
path_temp <- "data"
path_out  <- "output"

load(paste0(path_temp, "/df_math_4.Rdata"))
load(paste0(path_temp, "/df_math_8.Rdata"))
load(paste0(path_temp, "/df_read_tp4.Rdata"))
df_math_4$grade <- 4
df_math_8$grade <- 8

tp_4_reading$year <- 2011

yn <- function(x) ifelse(is.na(x), NA_real_, as.numeric(x %in% c(1, 2)))

## -- data --------------------------------------------------------------------
regdata        <- bind_rows(df_math_4, df_math_8)
regdata$y_conf <- yn(regdata$math_conf)
regdata$job    <- yn(regdata$math_job)       
regdata$female <- ifelse(regdata$gender == "Girls", 1, 0)
reg8           <- regdata %>% filter(grade == 8)

## -- estimation --------------------------------------------------------------
pv_coef <- function(d, controlled) {
  mean(vapply(1:5, function(pv) {
    rhs <- if (controlled) sprintf("y_conf + scoreperc_pv%d", pv) else "y_conf"
    m <- try(feols(as.formula(paste("job ~", rhs)), data = d,
                   weights = d$SENWGT, notes = FALSE), silent = TRUE)
    if (inherits(m, "try-error")) NA_real_ else unname(coef(m)["y_conf"])
  }, numeric(1)), na.rm = TRUE)
}

boot_se <- function(d, controlled) {
  cs   <- unique(d$IDCNTRY)
  rows <- split(seq_len(nrow(d)), d$IDCNTRY)
  bb <- vapply(seq_len(n_boot), function(b) {
    draw <- sample(cs, length(cs), replace = TRUE)
    pv_coef(d[unlist(rows[as.character(draw)]), ], controlled)
  }, numeric(1))
  sd(bb, na.rm = TRUE)
}

one_row <- function(label, d, controlled) {
  est <- pv_coef(d, controlled)
  se  <- boot_se(d, controlled)
  tibble(Model = label,
         `Coefficient (self-perceived ability)` = round(est, 4),
         `Bootstrap SE`   = round(se, 4),
         `95% CI (Low)`   = round(est - 1.96 * se, 4),
         `95% CI (High)`  = round(est + 1.96 * se, 4))
}

appendix_table <- bind_rows(
  one_row("Girls",        reg8 %>% filter(female == 1), FALSE),
  one_row("Girls, cond.", reg8 %>% filter(female == 1), TRUE),
  one_row("Boys",         reg8 %>% filter(female == 0), FALSE),
  one_row("Boys, cond.",  reg8 %>% filter(female == 0), TRUE)
)

write.xlsx(appendix_table, paste0(path_out, "/Table_A2.xlsx"), rowNames = FALSE)
print(appendix_table)
cat("Table_A2.xlsx written\n")
toc()