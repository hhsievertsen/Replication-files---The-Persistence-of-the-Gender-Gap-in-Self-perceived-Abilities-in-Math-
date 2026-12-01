# Create figure A2 for the math-gender-confidence-gap project, last edited by HHS on November 18, 2026
rm(list = ls())

library("tidyverse")
library("fixest")
library("patchwork")
library("openxlsx")
library("ggrepel")

## -- settings ---------------------------------------------------------------
set.seed(1909)


# setwd() removed for portability - run with the repo root as working directory


if (!file.exists("data")) stop("run this from the repo root")
path_temp <- "data"
path_out  <- "output"

load(paste0(path_temp, "/df_math_4.Rdata"))
load(paste0(path_temp, "/df_math_8.Rdata"))
load(paste0(path_temp, "/df_read_tp4.Rdata"))
df_math_4$grade <- 4
df_math_8$grade <- 8

yn <- function(x) ifelse(is.na(x), NA_real_, as.numeric(x %in% c(1, 2)))

## -- data --------------------------------------------------------------------
regdata8        <- df_math_8
regdata8$female <- ifelse(regdata8$gender == "Girls", 1, 0)

  # Mean confidence of bys
  regdata8$mathconfidence <- yn(regdata8$math_conf)
  
group_conf <- map_dfr(1:5, function(pv) {
  regdata8 %>%
    mutate(testscoregroup = pmax(1, pmin(100, ceiling(.data[[paste0("scoreperc_pv", pv)]])))) %>%
    group_by(female, testscoregroup) %>%
    summarise(confidence_of_group = weighted.mean(mathconfidence, SENWGT, na.rm = TRUE),
              .groups = "drop")
}) %>%
  group_by(female, testscoregroup) %>%
  summarise(confidence_of_group = mean(confidence_of_group), .groups = "drop")


  # Split
  male_conf <- group_conf %>% 
    filter(female == 0) %>%
    select(testscoregroup_m = testscoregroup,
          conf_m           = confidence_of_group)

  female_conf <- group_conf %>% 
    filter(female == 1) %>%
    select(testscoregroup_f = testscoregroup,
          conf_f           = confidence_of_group)

  # Join
  match_tbl <- male_conf %>%
  crossing(female_conf) %>%                 # all combinations
  filter(conf_f >= conf_m) %>%              # only those where female conf is high enough
  group_by(testscoregroup_m) %>%
  slice_min(testscoregroup_f, with_ties = FALSE) %>%  # pick the "first" such female group
  ungroup()%>%
  mutate(distance=(testscoregroup_f-testscoregroup_m),
        label=  paste0(testscoregroup_m, ".percentile male corresponds \n to ",testscoregroup_f,". percentile female."))

  # Creat chart 
  ggplot(match_tbl,aes(x=testscoregroup_m,y=testscoregroup_f))+
     geom_line(mapping=aes(x=testscoregroup_m,y=testscoregroup_m),color="grey",size=1)+
      geom_point(size=2)+
      geom_label_repel(data=match_tbl%>%filter(testscoregroup_m%in%c(25,50,75)),
          aes(label=label),nudge_y=25, nudge_x=-5,color="black")+
      theme_minimal() +
      theme(
        text = element_text(family = "serif", colour = "black"), 
        axis.title.x = element_text(family = "serif", size = 14), 
        axis.title.y = element_text(family = "serif", size = 14), 
        axis.text.x = element_text(family = "serif", size = 12),
        axis.text.y = element_text(family = "serif", size = 12, lineheight = 1.4), 
        plot.caption = element_text(family = "serif"),
        plot.subtitle = element_text(family = "serif"),
        legend.position = c(0.8,0.15),
          legend.direction = "horizontal"
      )+
    scale_colour_viridis_c()+
    labs(x="Boys test score percentile", y="Corresponding girl test score percentile",
  color="Share agreeing to 'I usually do well in mathematics'")

      ggsave(paste0(path_out,"/Figure_A2.png"),
              width = 10, 
              height =6, 
              dpi = 300               
      )




