# Create figure 3 for the math-gender-confidence-gap project, last edited by HHS on November 17, 2026
# Clear workspace
rm(list = ls())

# Bootstrap settings
set.seed(1909)
n_boot <-500

# Load libraries
library("modelsummary")
library("tidyverse")
library("fixest")
library("patchwork")
library("tictoc")

# Start timer
tic(paste("Bootstrap with ", n_boot, " iterations:"))
# Specify working directory
# setwd() removed for portability - run with the repo root as working directory
if (!file.exists("data")) stop("run this from the repo root")
# Path to data 
path_temp <- "data"
path_out<-"output"

# Load data
load(paste0(path_temp,"/df_math_4.Rdata"))
load(paste0(path_temp,"/df_math_8.Rdata"))
load(paste0(path_temp,"/df_read_tp4.Rdata"))
df_math_4$grade=4
df_math_8$grade=8



df_all<-rbind(df_math_4,df_math_8, fill=TRUE)

# Define above and below median

split_median <- function(d) {
  for (pv in 1:5)
    d[[paste0("group", pv)]] <- ifelse(d[[paste0("scoreperc_pv", pv)]] > 50, 2L, 1L)
  d
}
df_all       <- split_median(df_all)
tp_4_reading <- split_median(tp_4_reading)




# Define  confidence 
    df_all$mathconfidence<-ifelse(df_all$math_conf%in%c(1,2),1,0)
  tp_4_reading$readconfidence<-ifelse(tp_4_reading$read_conf%in%c(1,2),1,0)
# Define female
  df_all$female<-ifelse(df_all$gender%in%c("Girls"),1,0)
# Define new outcomes
  tp_4_reading$female<-ifelse(tp_4_reading$gender%in%c("Girls"),1,0)
  yn <- function(x) ifelse(is.na(x), NA_integer_, as.integer(x %in% c(1, 2)))
  df_all$teacher       <- yn(df_all$math_tch)
  df_all$parents       <- yn(df_all$math_prnts)
  df_all$job           <- yn(df_all$math_job)
  tp_4_reading$teacher <- yn(tp_4_reading$read_tch)

# Slicing fct
  get_data <- function(dat, gr) {
    d <- get(dat)
    # NB: parameter must NOT be called `grade`. Inside [.data.table the bare
    # name resolves to the COLUMN grade, so d$grade == grade is always TRUE
    # and the subset silently returns the full pooled sample.
    if (dat == "df_all") d[d$grade == gr, ] else d
  }

# Define bootstrap function
  # Function to run regression on each PV
  compute_estimates <- function(data, abovemedian, y, score_prefix, fe) {
        medvar <- abovemedian + 1
        betas <- vapply(1:5, function(pv) {
        dat_sub <- data[data[[paste0("group", pv)]] == medvar, ]
        reg <- feols(as.formula(sprintf("%s ~ female + %s%d | %s", y, score_prefix, pv, fe)),
                      data = dat_sub, weights = dat_sub$SENWGT,
                      cluster = "IDCNTRY", notes = FALSE)
        unname(coef(reg)["female"])
        }, numeric(1))
        mean(betas, na.rm = TRUE)
  }

  # Define bootstrap function
    bs <- function(data, abovemedian, ...) {
        countries <- unique(data$IDCNTRY)
        rows      <- split(seq_len(nrow(data)), data$IDCNTRY)
        betas     <- vapply(seq_len(n_boot), function(b) {
            draw      <- sample(countries, length(countries), replace = TRUE)
            boot_data <- data[unlist(rows[as.character(draw)]), ]
            boot_data$id_school_unique <- paste0(boot_data$id_school_unique, "_",
                                     rep(seq_along(draw), lengths(rows[as.character(draw)])))
            compute_estimates(boot_data, abovemedian, ...)
        }, numeric(1))
        list(beta = compute_estimates(data, abovemedian, ...),   # point estimate: real sample
          se   = sd(betas, na.rm = TRUE))                        # SE: bootstrap spread
    }

# List to store results
  specs <- tribble(
    ~label,                                                            ~dat,            ~y,               ~fe,                       ~grade,
    "I usually do well in mathematics",                                "df_all",        "mathconfidence", "id_school_unique + year",      4,
    "I usually do well in mathematics",                                "df_all",        "mathconfidence", "id_school_unique + year",      8,
    "My teacher tells me I am good\n at mathematics",                  "df_all",        "teacher",        "id_school_unique + year",      4,
    "My teacher tells me I am good\n at mathematics",                  "df_all",        "teacher",        "id_school_unique + year",      8,
    "My parents think it is important\n that I do well in mathematics","df_all",        "parents",        "id_school_unique + year",      8,
    "I would like a job that involves\n using mathematics",            "df_all",        "job",            "id_school_unique + year",      8,
    "I usually do well in reading",                                    "tp_4_reading",  "readconfidence", "id_school_unique",             4,
    "My teacher tells me I am a good reader",                          "tp_4_reading",  "teacher",        "id_school_unique",             4
  ) %>%
    crossing(above = c(0, 1))



# Generate results
results <- specs %>%
  mutate(est = pmap(list(dat, grade, above, y, fe),
                    \(dat, grade, above, y, fe)
                      bs(get_data(dat, grade), above, y, "scoreperc_pv", fe)),
         estimate  = map_dbl(est, "beta"),
         se        = map_dbl(est, "se"),
         conf.low  = estimate - 1.96 * se,
         conf.high = estimate + 1.96 * se,
         model     = paste0(ifelse(above == 1, "Top: ", "Bottom: "),
                            label, " (", grade, "th grade)")) %>%
  select(-est)
  plot <- list(data = results)


# Create Figure 3   

        # Identify top and bottom 
                plot$data <- plot$data %>%
                  mutate(
                    Group = ifelse(str_detect(model, "Top"), "Top", "Bottom") 
                  )
              
                plot$data <- plot$data %>%
                  mutate(
                    Statement = str_remove(model, "^(Top|Bottom): "),
                    Grade = case_when(
                      str_detect(Statement, "4th grade") ~ "4th Grade",
                      str_detect(Statement, "8th grade") ~ "8th Grade",
                      TRUE ~ NA_character_
                    )
                  )
                
        # Remove Grade from name
                plot$data <- plot$data %>%
                  mutate(Statement = str_remove(Statement, " \\(4th grade\\)| \\(8th grade\\)"))

                
          # Add new grouping variable: Theme (Outcome / Mechanisms / Implications)
                plot$data <- plot$data %>%
                  mutate(
                    Theme = case_when(
                      Statement == "I usually do well in mathematics" ~ "Outcome",
                      Statement %in% c(
                        "My parents think it is important\n that I do well in mathematics",
                        "My teacher tells me I am good\n at mathematics",
                        "My teacher tells me I am a good reader",
                        "I usually do well in reading"
                      ) ~ "Mechanisms",
                      Statement == "I would like a job that involves\n using mathematics" ~ "Implication",
                      TRUE ~ "Other"
                    )
                  )
                
            # Adjust order
                plot$data <- plot$data %>%
                  mutate(
                    Theme = factor(Theme, levels = c("Outcome", "Mechanisms", "Implication"))
                  )
                
                plot$data <- plot$data %>%
                  mutate(
                    Statement = fct_relevel(
                      Statement,
                      "I usually do well in mathematics",                # Outcome
                      "I usually do well in reading",                    # Mechanism
                      "My teacher tells me I am good\n at mathematics",    # Mechanism
                      "My teacher tells me I am a good reader",          # Mechanism
                      "My parents think it is important\n that I do well in mathematics",  # Mechanism
                      "I would like a job that involves\n using mathematics"                    # Implication
                    ) %>% fct_rev()
                  )
                
      # Create plot
                coef_plot_split <- ggplot(plot$data, aes(x = estimate, y = Statement, color = Group)) +
                  geom_point(position = position_dodge(width = 0.5), size = 0.9) + 
                  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), position = position_dodge(width = 0.5), width = 0) +
                  geom_vline(xintercept = 0, linetype = "dashed", color = "grey") +
                  
                  scale_color_manual(
                    values = c("Top" = "black", "Bottom" = "grey"),
                    labels = c("Below median", "Above median")
                  ) +
                  
                  # wrap only the DISPLAYED labels - the factor levels stay intact,
                  # because Theme/fct_relevel match on the exact original strings
                  scale_y_discrete(labels = function(x) str_wrap(gsub("\n", " ", x), width = 22)) +

                  facet_grid(Theme ~ Grade, scales = "free_y", space = "free_y") +
                  
                  labs(
                    title = "",
                    x = "Coefficient on Female",
                    y = "",
                    color = "Group",
                    caption = ""
                  ) +
                  coord_cartesian(xlim = c(-0.13, 0.08))+
                  theme_minimal() +
                  theme(
                    text = element_text(family = "serif", colour = "black"), 
                    legend.position = "bottom",
                    legend.title = element_text(size = 12, family = "serif"),
                    legend.text = element_text(size = 12, family = "serif"),
                    panel.grid.major.y = element_blank(),
                    axis.title.x = element_text(size = 12, family = "serif",  
                                                margin = margin(t = 5)), 
                    axis.text.x = element_text(size = 10, family = "serif"),
                    axis.text.y = element_text(size = 12, family= "serif"), 
                    strip.text.y.left = element_text(angle = 90, hjust = 0.5),
                    strip.text.y = element_text(size = 12, family = "serif"),
                    strip.text.x = element_text(size = 12, family = "serif", hjust = 0.5),
                    strip.placement = "outside",
                    panel.spacing.y = unit(1, "cm"),
                    panel.spacing.x = unit(1, "cm")
                  )
                
                print(coef_plot_split)
                ggsave(paste0(path_out,"/Figure_3.png"),
                       width = 7, 
                       height = 9, 
                       dpi = 300               
                )
save(results,file=paste0(path_temp,"/df_results_figure_3.Rdata"))                
toc()

             
                
                
  