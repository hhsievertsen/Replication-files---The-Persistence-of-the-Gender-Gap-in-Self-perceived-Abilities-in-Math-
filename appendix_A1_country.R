# Create figure A1 for the math-gender-confidence-gap project, last edited by HHS on November 18, 2026
rm(list = ls())

library("tidyverse")
library("fixest")
library("patchwork")
library("openxlsx")
library("ggrepel")
library("tictoc")


## -- settings ---------------------------------------------------------------
set.seed(1909)
n_boot <-500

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

## -- estimation --------------------------------------------------------------
## Coefficient averaged over the five plausible values.
pv_beta <- function(d) {
  mean(vapply(1:5, function(pv) {
    f <- as.formula(sprintf(
      "mathconfidence ~ female + scoreperc_pv%d | id_school_unique", pv))
    m <- try(feols(f, data = d, weights = d$SENWGT, notes = FALSE), silent = TRUE)
    if (inherits(m, "try-error")) NA_real_ else unname(coef(m)["female"])
  }, numeric(1)), na.rm = TRUE)
}

country_estimates <- function(dat) {
  dat %>%
    group_by(IDCNTRY) %>%
    group_modify(~ {
      d       <- .x
      point   <- pv_beta(d)
      schools <- unique(d$id_school_unique)
      rows    <- split(seq_len(nrow(d)), d$id_school_unique)
      bb <- vapply(seq_len(n_boot), function(b) {
        draw <- sample(schools, length(schools), replace = TRUE)
        bd   <- d[unlist(rows[draw]), ]
        bd$id_school_unique <- rep(seq_along(draw), lengths(rows[draw]))
        pv_beta(bd)
      }, numeric(1))
      se <- sd(bb, na.rm = TRUE)
      tibble(gender_gap = point, se = se,
             ci_low = point - 1.96 * se, ci_high = point + 1.96 * se)
    }) %>%
    ungroup()
}

prep <- function(d) {
  d$mathconfidence <- yn(d$math_conf)
  d$female         <- ifelse(d$gender == "Girls", 1, 0)
  d
}
regdata4 <- prep(df_math_4)
regdata8 <- prep(df_math_8)

    country_lookup <- tibble::tibble(
      IDCNTRY = c(
        8, 12, 31, 36, 40, 48, 51, 70, 72, 76, 100, 124, 152, 158, 170, 191, 196,
        203, 208, 222, 246, 250, 268, 276, 340, 344, 348, 360, 364, 372, 380, 392,
        398, 400, 410, 411, 414, 428, 440, 446, 470, 498, 499, 504, 512, 528, 554,
        578, 586, 608, 616, 620, 634, 642, 643, 682, 688, 702, 703, 705, 710, 724,
        752, 764, 784, 788, 792, 804, 807, 840, 860, 887, 926, 927, 928, 956, 957,
        6887,233, 275, 288, 376, 422, 458, 760, 818, 891, 384, 496
      ),
      
      Country = c(
        "ALB", "DZA", "AZE", "AUS", "AUT", "BHR", "ARM", "BIH", "BWA", "BRA", "BGR", "CAN",
        "CHL", "TWN", "COL", "HRV", "CYP", "CZE", "DNK", "SLV", "FIN", "FRA", "GEO", "DEU",
        "HND", "HKG", "HUN", "IDN", "IRN", "IRL", "ITA", "JPN", "KAZ", "JOR", "KOR", "XKX",
        "KWT", "LVA", "LTU", "MAC", "MLT", "MDA", "MNE", "MAR", "OMN", "NLD", "NZL", "NOR",
        "PAK", "PHL", "POL", "PRT", "QAT", "ROU", "RUS", "SAU", "SRB", "SGP", "SVK", "SVN",
        "ZAF", "ESP", "SWE", "THA", "ARE", "TUN", "TUR", "UKR", "MKD", "USA", "UZB", "YEM",
        "GBR", "SCO", "NIR", "BFL", "BFR", "YE6",
        # New additions
        "EST", "PSE", "GHA", "ISR", "LBN", "MYS", "SYR", "EGY", "SRB", "CIV", "MNG"
      ),
      country_name = c(
        "Albania", "Algeria", "Azerbaijan", "Australia", "Austria", "Bahrain", "Armenia", "Bosnia and Herzegovina",
        "Botswana", "Brazil", "Bulgaria", "Canada", "Chile", "Chinese Taipei", "Colombia", "Croatia", "Cyprus",
        "Czech Republic", "Denmark", "El Salvador", "Finland", "France", "Georgia", "Germany", "Honduras",
        "Hong Kong SAR", "Hungary", "Indonesia", "Iran", "Ireland", "Italy", "Japan", "Kazakhstan", "Jordan",
        "Korea, Rep.", "Kosovo", "Kuwait", "Latvia", "Lithuania", "Macao SAR", "Malta", "Moldova", "Montenegro",
        "Morocco", "Oman", "Netherlands", "New Zealand", "Norway", "Pakistan", "Philippines", "Poland", "Portugal",
        "Qatar", "Romania", "Russian Federation", "Saudi Arabia", "Serbia", "Singapore", "Slovak Republic",
        "Slovenia", "South Africa", "Spain", "Sweden", "Thailand", "United Arab Emirates", "Tunisia", "Turkey",
        "Ukraine", "North Macedonia", "United States", "Uzbekistan", "Yemen", "England", "Scotland",
        "Northern Ireland", "Belgium (Flemish)", "Belgium (French)", "Yemen (6th)",
        "Estonia", "Palestinian Nat'l Auth.", "Ghana", "Israel", "Lebanon", "Malaysia",
        "Syrian Arab Republic", "Egypt", "Serbia and Montenegro", "Cote d'Ivoire", "Mongolia"
      )
    )

estimates_math4 <- country_estimates(regdata4) %>% left_join(country_lookup, by = "IDCNTRY")
estimates_math8 <- country_estimates(regdata8) %>% left_join(country_lookup, by = "IDCNTRY")

panel_plot <- function(est, title) {
  est <- est %>% arrange(gender_gap) %>%
    mutate(country_name = factor(country_name, levels = country_name))
  ggplot(est, aes(x = country_name, y = gender_gap)) +
    geom_point(color = "black", size = 2) +
    geom_errorbar(aes(ymin = ci_low, ymax = ci_high), width = 0.2, color = "gray50") +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
    coord_flip() +
    labs(title = title, x = "", y = "Coefficient on 'Female'") +
    theme_minimal() +
    theme(
      text = element_text(family = "serif", colour = "black"),
      axis.title.x = element_text(family = "serif", size = 14),
      axis.title.y = element_text(family = "serif", size = 14),
      axis.text.x  = element_text(family = "serif", size = 12),
      axis.text.y  = element_text(family = "serif", size = 12, lineheight = 1.4),
      plot.caption = element_text(family = "serif"),
      plot.subtitle = element_text(family = "serif"),
      legend.position = "none"
    )
}

fig1 <- panel_plot(estimates_math4, "Grade 4")
fig2 <- panel_plot(estimates_math8, "Grade 8")

print(fig1 + fig2)
ggsave(paste0(path_out, "/Figure_A1.png"), width = 10, height = 10, dpi = 300)

## -- assemble for table ----------------------------------------------------------------
fmt <- function(est, suffix) {
  est %>%
    select(country_name, gender_gap, ci_low, ci_high) %>%
    mutate(across(where(is.numeric), ~ round(., 4))) %>%
    rename_with(~ paste0(.x, suffix), -country_name)
}

appendix_table <- full_join(fmt(estimates_math4, " (Grade 4)"),
                            fmt(estimates_math8, " (Grade 8)"),
                            by = "country_name") %>%
  rename_with(~ sub("^gender_gap", "Coefficient", .x)) %>%
  rename_with(~ sub("^ci_low",     "95% CI (Low)", .x)) %>%
  rename_with(~ sub("^ci_high",    "95% CI (High)", .x)) %>%
  arrange(country_name)

write.xlsx(appendix_table, paste0(path_out, "/Table_A1.xlsx"), rowNames = FALSE)

toc()
