# Create figure A3 for the math-gender-confidence-gap project, last edited by HHS on November 18, 2026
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

tp_4_reading$year <- 2011


yn <- function(x) ifelse(is.na(x), NA_real_, as.numeric(x %in% c(1, 2)))

    # Define Plot function 
    generate_plot <- function(data, grade, ytitle=" ",xtitle=" ",ylim=c(-1,1),yvar) {
      plotdata <- data %>%
        mutate(y_conf = ifelse(is.na({{ yvar }}), NA_real_,
                               as.numeric({{ yvar }} %in% c(1, 2)))) %>%
        pivot_longer(cols = starts_with("scoreperc_pv"),
                     names_to = "PV", values_to = "Value") %>%
        mutate(x_perc = round(Value, 1)) %>%
        group_by(x_perc, gender, year, PV) %>%
        summarise(y = weighted.mean(y_conf, SENWGT, na.rm = TRUE), .groups = "drop") %>%
        group_by(x_perc, gender, year) %>%
        summarise(y = mean(y, na.rm = TRUE), .groups = "drop") %>%
        group_by(x_perc, gender) %>%
        summarise(y = mean(y, na.rm = TRUE), n_years = n_distinct(year), .groups = "drop")

      # Create chart
          ggplot(data = plotdata, aes(x = x_perc, y = y, color = gender, shape = gender)) +
            geom_point(alpha = 0.3, size = 0.1) +  
            geom_smooth(method = "loess", se = FALSE, linewidth = 1) +
            labs(
              title = paste(grade),
              y = ytitle,
              x = xtitle,
              color=" ",shape=" ",
              x="National test score percentile"
            ) +
            scale_y_continuous(
              labels = scales::label_percent(accuracy = 1) 
            )  +
                         coord_cartesian(ylim = ylim)+
            scale_color_manual(values = c("Boys" = "#E69F00", "Girls" = "#009E73")) + 
             scale_x_continuous(limits = c(0,100),breaks=c(0,25,50,75,100))+  
            scale_shape_manual(values = c("Boys" = 19, "Girls" = 15)) +  
            theme_minimal(base_size = 14) +
            theme(
              plot.title = element_blank(), 
              axis.title.y = element_text(size = 10, family = "serif"),
              axis.title.x = element_text(size = 10, family = "serif"),
              axis.text.y = element_text(size = 12, family = "serif"),
              axis.text.x = element_text(size = 12, family = "serif"), 
              legend.position = "none", 
              text = element_text(family = "serif")
            )
    }
 
     
        df_math_8$teacher<-yn(df_math_8$math_tch)
        df_math_8$parents<-yn(df_math_8$math_prnts)
       df_math_4$teacher<-yn(df_math_4$math_tch)
    # Generate plot for each grade  and outcome
      # Confidence Grade 8 
        plot_8g_confidence <- generate_plot(
          data = df_math_8,
          grade = "8th grade",
          ytitle="",
          ylim=c(0.5,1),
          yvar=math_conf
        )
      plot_8g_confidence
      # Teacher Grade 8 
        plot_8g_teacher <- generate_plot(
          data = df_math_8,
          grade = " ",
          yvar=teacher,
          ytitle=" ",
                    ylim=c(0.2,1),
        )
        plot_8g_teacher
       # Parents Grade 8 
        plot_8g_parents <- generate_plot(
          data = df_math_8,
          grade = " ",
          yvar=parents,
          ytitle=" ",
                    ylim=c(0.6,1)
        )

        plot_8g_parents
            # Job maths
   # Job Grade 8 
        plot_8g_job<- generate_plot(
          data = df_math_8,
          grade = " ",
          yvar=math_job,
          ytitle=" ",
                    ylim=c(0,1),
          xtitle="National test score percentile"
        )
plot_8g_job
       # Confidence Grade 4 
        plot_4g_confidence <- generate_plot(
          data = df_math_4,
          grade = "4th grade",
          yvar=math_conf,
                       ylim=c(0.5,1),
          ytitle="I usually do well\n in maths"
        )
      plot_4g_confidence
      # Teacher Grade 4 
        plot_4g_teacher <- generate_plot(
          data = df_math_4,
          ytitle = "My teacher tells me\n I am good at maths",
          grade=" ",
                  ylim=c(0.2,1),
          yvar=teacher
        )
        plot_4g_teacher

      # Reading in grade 4
    tp_4_reading$readconfidence<-yn(tp_4_reading$read_conf)
    plot_4g_reading <- generate_plot(
          data = tp_4_reading,
          ytitle = "I usually do well\n in reading",
          grade=" ",
                       ylim=c(0.6,1),
          yvar=readconfidence
        )
        plot_4g_reading

          # Reading in grade 4,teacher
     tp_4_reading$teacher<-yn(tp_4_reading$read_tch)
    plot_4g_reading_teacher <- generate_plot(
          data = tp_4_reading,
          ytitle = "My teacher tells me\n I am a good reader",
          grade=" ",
                       ylim=c(0.5,1),
          yvar=teacher
        )
        plot_4g_reading_teacher

library(grid)   # for unit()

# helper themes for patchwork rows
no_x <- theme(
  axis.title.x = element_blank(),
  axis.text.x  = element_blank(),
  axis.ticks.x = element_blank()
)
no_x <- theme(
  axis.text.x  = element_blank(),
  axis.ticks.x = element_blank(),
                axis.title.x = element_blank(),
                axis.line.x = 
                  element_blank()
)
# column headers: generate_plot blanks plot.title for every panel, so re-enable
# it only on the top row - otherwise the grade label repeats six times.
col_title <- function(t) list(
  labs(title = t),
  theme(plot.title = element_text(size = 14, family = "serif", hjust = 0.5))
)

tight <- theme(
  plot.margin      = margin(1, 1, 1, 1),
  panel.spacing    = unit(0.15, "lines")   # tighten within-plot spacing
)

# an "empty" plot that behaves better than plot_spacer()
blank_panel <- ggplot() + theme_void() + theme(plot.margin = margin(1,1,1,1))


blank_panel <- ggplot() + theme_void()
y_title_panel <- function(ytitle,ylim=c(0,1)) {
  ggplot() +theme_void()+
    labs(y = ytitle) +
    theme(
      axis.title.y = element_text(
        size = 10,
        family = "serif",
        angle = 90,
        vjust = 1
      )
    )+labs(x="National test score percentile")+
                 scale_x_continuous(limits = c(0,100),breaks=c(0,25,50,75,100))+
    theme(axis.text.x = element_text(size = 12, family = "serif"),
                axis.text.y = element_text(size = 12, family = "serif"),
             axis.line.x = element_line(color="grey") ,
            axis.ticks.x =   element_line(color="grey"),
                        axis.title.x = element_text(size = 10, family = "serif"), )+
        scale_y_continuous(
              limits = ylim, 
              labels = scales::label_percent(accuracy = 1) 
            ) 
}
blank_y_label1 <- y_title_panel(
  "My parents think it is\nimportant that I do\nwell in mathematics",c(0.6,1)
)
blank_y_label2 <- y_title_panel(
  "I would like a job that\ninvolves using\nmathematics"
)
no_y_ticks <- theme(
  axis.text.y  = element_blank(),
  axis.ticks.y = element_blank()
)
blank_panel <- ggplot(data.frame(x = NA_real_, y = NA_real_), aes(x, y)) +
  geom_point(alpha = 0) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid = element_blank(),
    axis.title.x = element_blank(),
    axis.title.y =element_text(size=8),
    axis.text  = element_blank(),
    axis.ticks = element_blank(),
    plot.title=element_blank()
  )+ scale_x_continuous(expand = expansion(mult = 0))+labs(y=" ",title=" ")

final_plot <-
  ((plot_4g_confidence + no_x + col_title("4th Grade")) |
   (plot_8g_confidence + no_x + no_y_ticks + col_title("8th Grade"))) /
  ((plot_4g_reading    + no_x) | blank_panel) /
  ((plot_4g_teacher    + no_x) | (plot_8g_teacher + no_x + no_y_ticks)) /
  ((plot_4g_reading_teacher + no_x) | blank_panel) /
  (blank_y_label1+ no_x | plot_8g_parents + no_y_ticks+ no_x) /
  (blank_y_label2 | plot_8g_job + no_y_ticks) /
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom",    panel.spacing = unit(0.5, "lines"))
final_plot

     # Save chart
      ggsave(paste0(path_out,"/Figure_A3.png"),
           width = 10, 
           height = 12, 
           dpi = 300               
    )
